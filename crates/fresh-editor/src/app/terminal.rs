//! Terminal integration for the Editor
//!
//! This module provides methods for the Editor to interact with the terminal system:
//! - Opening new terminal sessions
//! - Closing terminals
//! - Rendering terminal content
//! - Handling terminal input
//!
//! # Role in Incremental Streaming Architecture
//!
//! This module handles mode switching between terminal and scrollback modes.
//! See `crate::services::terminal` for the full architecture diagram.
//!
//! ## Mode Switching Methods
//!
//! - [`Window::sync_terminal_to_buffer`]: Terminal → Scrollback mode
//!   - Appends visible screen (~50 lines) to backing file
//!   - Loads backing file as read-only buffer
//!   - Performance: O(screen_size) ≈ 5ms
//!
//! - [`Editor::enter_terminal_mode`]: Scrollback → Terminal mode
//!   - Truncates backing file to remove visible screen tail
//!   - Resumes live terminal rendering
//!   - Performance: O(1) ≈ 1ms

use super::window::{ExitedTerminal, TerminalBuffer, Window};
use super::{BufferId, BufferMetadata, Editor};
use crate::model::event::LeafId;
use crate::services::authority::TerminalWrapper;
use crate::services::terminal::TerminalId;
use crate::state::EditorState;
use crate::view::split::SplitViewState;
use fresh_editor_core::model::host_path::AsHostPath;
use fresh_i18n::t;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;

/// Filesystem for terminal scrollback backing/log files.
///
/// The integrated terminal's PTY is always spawned on the **local** host —
/// even an SSH terminal runs `ssh` as a *local* child process — and the PTY
/// read loop renders scrollback into the backing file on the local disk via
/// `std::fs` (`services/terminal/manager.rs`). Those files therefore always
/// live on the local machine, at a path under the local `data_dir`,
/// independent of the session's (possibly remote) authority filesystem.
///
/// Routing their create / append / truncate / read through the *remote*
/// authority filesystem (issue #2424) made every scrollback-mode toggle do a
/// blocking SSH round-trip against a path that only exists locally: it hung
/// the UI for the round-trip and failed with "Failed to truncate terminal
/// backing file", leaving the scrollback view empty. Always use this local
/// handle for terminal backing/log files so it stays consistent with the read
/// loop. This honours the "use the `FileSystem` trait" rule (it returns a
/// trait object, never raw `std::fs` at the call site) while pinning the
/// backend to local — the correct backend for a local artifact.
pub(crate) fn terminal_backing_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
    Arc::new(crate::model::filesystem::StdFileSystem)
}

/// Bracketed-paste start marker, sent to a child that asked for DECSET 2004
/// before the pasted text. See [`Window::send_terminal_paste`].
const PASTE_START: &str = "\x1b[200~";

/// Bracketed-paste end marker, sent after the pasted text.
const PASTE_END: &str = "\x1b[201~";

/// How often [`Window::sync_terminal_titles`] polls each terminal's
/// foreground process group for tmux-style tab auto-naming. Frequent enough
/// to feel responsive when a command starts/exits, infrequent enough that
/// the per-terminal `tcgetpgrp` + `/proc` read is negligible. Also drives
/// the editor's periodic-redraw deadline so the tab refreshes while idle.
pub(crate) const FG_POLL_INTERVAL: std::time::Duration = std::time::Duration::from_millis(1000);

/// Spawn options for [`Window::create_plugin_terminal`], grouped so the
/// call takes one argument instead of seven.
pub struct PluginTerminalSpec {
    pub cwd: Option<PathBuf>,
    pub direction: Option<crate::model::event::SplitDirection>,
    pub ratio: Option<f32>,
    /// Split focus: whether the new terminal becomes the active leaf.
    pub focus: bool,
    pub persistent: bool,
    pub command: Option<Vec<String>>,
    pub title: Option<String>,
    /// Extra environment variables applied to the terminal's child
    /// process, on top of the inherited + activated env. Applied after
    /// the control vars (`TERM`, `FRESH_SESSION`). Empty adds nothing.
    pub env: HashMap<String, String>,
    /// Run on this computer rather than the window's authority (an SSH
    /// host, a container): see [`Window::spawn_local_terminal_session`].
    pub local: bool,
}

/// Assemble the extra env for a terminal that hosts an agent which may drive
/// the editor from its shell.
///
/// Always advertises `FRESH_BIN` — this editor's own executable path — so a
/// nested `fresh` or a Fresh-CLI-taught agent invokes the EXACT build running
/// here, never some other `fresh` earlier on PATH (its `--cmd` verbs then match
/// this build). This duplicates what the terminal manager already injects
/// universally, on purpose: it guarantees `FRESH_BIN` rides the child's env
/// regardless of the manager's own cwd/socket state.
///
/// When `allow_script` is set, mints an unforgeable capability token bound to
/// `window` and injects it as `FRESH_CMD_TOKEN`, alongside `FRESH_SESSION` —
/// ensuring the control socket is listening first so a token never ships
/// without a session to talk to. Token minting is deliberately caller-driven
/// (opt-in), never blanket: the capability is "may drive this editor as a
/// plugin would", which belongs only in terminals a caller explicitly grants it
/// to, not in every spawned subprocess.
///
/// **`runs_here` false adds nothing at all.** All three names describe *this*
/// computer: `FRESH_BIN` is a path in this process's filesystem, `FRESH_SESSION`
/// names a unix socket under this user's runtime dir, and `FRESH_CMD_TOKEN` is
/// resolved by the server listening on it. A terminal whose shell runs on an
/// SSH host or inside a container ([`Window::terminals_run_elsewhere`]) can
/// reach none of them, so every `fresh --cmd …` an agent there runs is aimed at
/// a socket and a binary that do not exist on its machine (fresh#4057). The
/// token is also a bearer capability — "may drive this editor as a plugin
/// would" — and the one thing bounding it is that it never leaves the pane's
/// own machine, so handing it to another host would widen the grant while
/// buying nothing.
///
/// This is the rule the terminal manager already applies to the two it injects
/// itself (`build_shell_command` skips `FRESH_SESSION` / `FRESH_BIN` for a
/// `manages_cwd` wrapper, with the same reasoning in its doc comment), carried
/// over to the ones a caller hands it — which is exactly where a plain
/// terminal's env and an agent's diverged (fresh#4057). The two gates are not
/// identical, though: the manager reads the *resolved per-spawn* wrapper, so a
/// workspace-server backend — whose explicit-argv wrapper is `manages_cwd:
/// false` with the server's own `pty` — still has those two stamped into a
/// child that runs on the server's host. That leaks nothing usable (a path and
/// a socket name, no token) and this gate withholds all three there, but it is
/// a separate per-spawn gap, not something to read this comment as covering.
///
/// Relaying the control channel to the remote, so the handles could be made to
/// mean something there, is a separate and unbuilt design — see
/// `docs/internal/agent-fresh-cli-exposure-plan.md`.
///
/// Shared by `create_window_with_terminal` (agents born in a new window) and
/// `handle_create_terminal` (agents spawned into an existing window) so both
/// paths mint and inject identically. `base_env` seeds the map (plugin-supplied
/// env, empty when omitted) and is returned untouched when `runs_here` is
/// false: what a plugin asked for is its own business, these three are ours.
pub(crate) fn agent_command_env(
    window: fresh_core::WindowId,
    base_env: Option<HashMap<String, String>>,
    allow_script: bool,
    runs_here: bool,
) -> HashMap<String, String> {
    let mut env = base_env.unwrap_or_default();
    if !runs_here {
        return env;
    }
    if let Ok(exe) = std::env::current_exe() {
        if let Some(exe) = exe.to_str() {
            env.insert("FRESH_BIN".to_string(), exe.to_string());
        }
    }
    if allow_script {
        match crate::session_daemon::local_control::start() {
            Ok(session_id) => {
                env.insert("FRESH_SESSION".to_string(), session_id.to_string());
            }
            // The token still ships (it is what authorizes the agent), but with
            // no socket to present it to every `fresh --cmd …` the agent runs
            // fails with "not inside a Fresh session". Silently swallowing that
            // made it look like the CLI itself was broken, so say what happened
            // — the cause is environmental (e.g. a socket path over the
            // platform's `sun_path` limit), not something the agent can fix.
            Err(e) => tracing::warn!(
                "Local control socket unavailable ({}); the agent terminal gets a \
                 command token but no FRESH_SESSION to use it with",
                e
            ),
        }
        let token = crate::session_daemon::command_access::mint(
            crate::session_daemon::command_access::Grant::new(Some(window), true),
        );
        env.insert("FRESH_CMD_TOKEN".to_string(), token);
    }
    env
}

impl Window {
    /// Remember which capability token `terminal_id`'s freshly-spawned child
    /// was handed, reading it out of the env [`agent_command_env`] built.
    ///
    /// A no-op for a terminal spawned without `allowScript` (no token in the
    /// map), so every spawn site can call it unconditionally. The membership
    /// this records is what workspace capture persists and what a later
    /// restore/respawn re-mints from.
    pub(crate) fn record_terminal_script_token(
        &mut self,
        terminal_id: TerminalId,
        env: &HashMap<String, String>,
    ) {
        if let Some(token) = env.get("FRESH_CMD_TOKEN") {
            self.terminal_script_tokens
                .insert(terminal_id, token.clone());
        }
    }

    /// Re-arm the script capability for a terminal being spawned from a
    /// *remembered* grant — workspace restore, an exited agent's restart, a
    /// remote reconnect — and return the env to inject into the new PTY child.
    ///
    /// The grant is re-minted rather than carried: the token table is
    /// in-memory and process-global, so the token a previous editor run
    /// handed this terminal resolves to nothing here, and within one run the
    /// respawned child never inherits the dead one's environment anyway.
    /// Without this a restored agent comes back able to *reach* the editor
    /// (`FRESH_SESSION` is injected for every local terminal) but not to drive
    /// it — every `fresh --cmd script run` fails with "no capability token:
    /// script evaluation is not authorized" until the workspace is recreated
    /// from scratch (fresh#2903).
    ///
    /// The new token is bound to *this* window, which is the right target: a
    /// restored workspace is a new `WindowId`, and the terminal is coming back
    /// inside it. Any token the terminal's previous incarnation held is
    /// revoked on the way past so repeated restarts don't pile up live grants.
    ///
    /// `key` is the terminal id the token is filed under — the predicted id at
    /// restore, the dying terminal's id at respawn. Callers re-key it onto the
    /// real id afterwards, exactly as they do for the backing/log paths.
    ///
    /// `runs_here` is the respawned terminal's own answer to "does this child
    /// run on this computer" — the window's authority, unless the terminal was
    /// opened `local` — and false re-mints nothing, for the reasons
    /// [`agent_command_env`] gives. A grant saved by an older build, or by a
    /// window that has since been re-attached to a remote backend, therefore
    /// does not come back as a token shipped to another host.
    pub(crate) fn remint_terminal_script_env(
        &mut self,
        key: TerminalId,
        runs_here: bool,
    ) -> HashMap<String, String> {
        if let Some(stale) = self.terminal_script_tokens.remove(&key) {
            crate::session_daemon::command_access::revoke(&stale);
        }
        let env = agent_command_env(self.id.clone(), None, true, runs_here);
        self.record_terminal_script_token(key, &env);
        env
    }

    /// Move a terminal's script-token entry onto the id the manager actually
    /// handed out, for the spawn paths that have to guess the id up front.
    pub(crate) fn rekey_terminal_script_token(&mut self, from: TerminalId, to: TerminalId) {
        if from == to {
            return;
        }
        if let Some(token) = self.terminal_script_tokens.remove(&from) {
            self.terminal_script_tokens.insert(to, token);
        }
    }

    /// Whether `terminal_id`'s child holds a script capability token — the
    /// grant workspace capture persists and a respawn re-mints.
    pub(crate) fn terminal_has_script_access(&self, terminal_id: TerminalId) -> bool {
        self.terminal_script_tokens.contains_key(&terminal_id)
    }
}

/// A tab name with the mark of a terminal on this computer in a window whose
/// terminals otherwise run elsewhere: `bash (local)`.
fn local_title(name: &str) -> String {
    t!("terminal.local_title", name = name).to_string()
}

/// Build a [`TerminalWrapper`] that runs `argv` directly as a local PTY child,
/// mirroring `Authority::terminal_command`'s `CommandWrap::Direct` arm but
/// unconditionally local — it consults no window authority. Used for terminals
/// that must run on the host where `fresh` itself runs (the self-update flow),
/// never on a window's remote backend.
fn local_direct_wrapper(argv: &[String]) -> TerminalWrapper {
    match argv.split_first() {
        Some((cmd, rest)) => TerminalWrapper {
            command: cmd.clone(),
            args: rest.to_vec(),
            manages_cwd: false,
            pty: None,
        },
        None => TerminalWrapper::host_shell(),
    }
}

impl Window {
    /// Resolve the terminal wrapper used to spawn a new integrated
    /// terminal in this window, applying the `terminal.shell` config
    /// override on top of the authority's wrapper when appropriate.
    ///
    /// See `TerminalWrapper::with_user_shell_override` for the override
    /// rules; this is just the per-window wiring that supplies the
    /// active config.
    /// Whether this window's terminals run on another machine: its wrapper
    /// relays the shell (`ssh …`, `docker exec …`) and pins the remote cwd
    /// itself, where a local shell leaves cwd to the PTY — or its backend wraps
    /// an explicit argv so that runs there too. See
    /// [`Authority::terminals_run_here`](crate::services::authority::Authority::terminals_run_here)
    /// for why both halves count.
    pub(crate) fn terminals_run_elsewhere(&self) -> bool {
        !self.authority().terminals_run_here()
    }

    pub(crate) fn resolved_terminal_wrapper(&self) -> TerminalWrapper {
        self.authority()
            .terminal_wrapper
            .clone()
            .with_user_shell_override(self.resources.config.terminal.shell.as_ref())
    }

    /// The activated-environment delta (venv/direnv/mise) to apply to a newly
    /// spawned terminal, so it inherits the same env that LSP servers and
    /// `spawnProcess` already get (issue #2355; see
    /// docs/internal/uniform-env-activation-design.md). Captured only for a
    /// **local** host shell: `manages_cwd` marks docker/ssh-style wrappers whose
    /// inner shell runs on another host, where this locally-captured delta would
    /// be both wrong and unreachable (the env this `CommandBuilder` sets lands on
    /// the `docker`/`ssh` client process, not the remote shell). Those backends
    /// apply their own delta in the wrapper (the per-backend apply paths in the
    /// design doc). Empty when no env is active or capture fails — the terminal
    /// degrades to the inherited env exactly as before.
    pub(crate) fn terminal_env_delta(
        &self,
        wrapper: &TerminalWrapper,
    ) -> crate::services::env_provider::EnvDelta {
        if wrapper.manages_cwd {
            return crate::services::env_provider::EnvDelta::default();
        }
        self.authority().env_provider.current_local_delta_blocking()
    }

    /// Apply the activated environment to a *re-parented* terminal wrapper
    /// (SSH / container), the remote counterpart of [`Self::terminal_env_delta`]
    /// (which handles the local host shell via `CommandBuilder.env`). For SSH,
    /// rewrite the remote login-shell `exec` into a python3 launcher that
    /// captures + applies the activation on the remote before handing off to the
    /// user's shell, so the SSH terminal sees the same env LSP/`spawnProcess`
    /// already get (issue #2355). Returns the wrapper unchanged when no env is
    /// active or the wrapper isn't an SSH re-parent. (Container backends apply
    /// their captured env through their own wrapper flags; see the design doc.)
    pub(crate) fn apply_remote_terminal_env(
        &self,
        mut wrapper: TerminalWrapper,
    ) -> TerminalWrapper {
        use crate::services::remote::{ssh_remote_env_launcher, SSH_EXEC_LOGIN_SHELL};

        if wrapper.command == "ssh" && self.authority().env_provider.is_active() {
            let recipe = self.authority().env_provider.snippet();
            if let Some(last) = wrapper.args.last_mut() {
                if last.contains(SSH_EXEC_LOGIN_SHELL) {
                    // The SSH terminal command is `exec sh -c '<script>'`
                    // (see `build_ssh_remote_args`); the exec tail we're
                    // replacing lives *inside* that single-quoted literal, so
                    // the launcher's own single quotes must be re-quoted as
                    // `'\''` to stay within the literal instead of closing it.
                    let launcher = ssh_remote_env_launcher(&recipe).replace('\'', "'\\''");
                    *last = last.replace(SSH_EXEC_LOGIN_SHELL, &launcher);
                }
            }
        }
        wrapper
    }

    /// Get terminal dimensions appropriate for spawning a PTY in this
    /// window. Derived from the window's cached screen size minus a
    /// small constant for menu/status chrome.
    pub(crate) fn get_terminal_dimensions(&self) -> (u16, u16) {
        let cols = self.terminal_width.saturating_sub(2).max(40);
        let rows = self.terminal_height.saturating_sub(4).max(10);
        (cols, rows)
    }

    /// The grid a terminal shown in `split` is given: the pane's content slot
    /// together with its scrollbar column, as the last layout placed it. The
    /// live grid hides the bar and paints into all of it, so a program is told
    /// exactly the cells it is shown in; scroll-back shows the bar over the
    /// same grid without resizing the PTY (a resize would reflow the history
    /// being read, and make the shell redraw). Before the first layout there
    /// is no slot yet: estimate it from the pane's box (a tab row, a scrollbar
    /// row). `None` for a pane the layout did not place, or placed empty.
    pub(crate) fn terminal_grid_in(
        &self,
        split: crate::model::event::LeafId,
    ) -> Option<(u16, u16)> {
        let (cols, rows) = match self.pane_rects.grid(split) {
            Some(grid) if grid.width > 0 && grid.height > 0 => (grid.width, grid.height),
            _ => {
                let pane = self.pane_rects.pane(split)?;
                (pane.width.saturating_sub(1), pane.height.saturating_sub(2))
            }
        };
        (cols > 0 && rows > 0).then_some((cols, rows))
    }

    /// Spawn a new PTY-backed terminal session in this window and
    /// record its log/backing files. Returns the terminal id on
    /// success — does **not** create a buffer or attach to any
    /// split. Callers are responsible for the rest of the wiring
    /// (see `create_terminal_buffer_attached` /
    /// `create_terminal_buffer_detached`).
    ///
    /// `cwd` defaults to this window's `root` when None. `persistent`
    /// controls whether the backing files use stable names
    /// (`fresh-terminal-N.{log,txt}`) so workspace restore can find
    /// them, or per-spawn ephemeral suffixes
    /// (`fresh-terminal-eph-N-<ts>.{log,txt}`); non-persistent
    /// terminals are also added to `ephemeral_terminals` so the
    /// workspace serialiser skips them.
    ///
    /// On spawn failure the error is logged and a status message is
    /// set on this window; the caller gets `None` back.
    pub fn spawn_terminal_session(
        &mut self,
        cwd: Option<PathBuf>,
        persistent: bool,
        command_override: Option<Vec<String>>,
        extra_env: HashMap<String, String>,
    ) -> Option<TerminalId> {
        self.spawn_terminal_session_impl(cwd, persistent, command_override, extra_env, false)
    }

    /// Like [`Self::spawn_terminal_session`] but builds the command wrapper from
    /// the **local host** rather than this window's authority, so `argv` runs
    /// where the editor process itself runs even when the window is attached to
    /// a remote (SSH / container) authority. Without `argv` it starts the local
    /// shell (honouring `terminal.shell`). Without `cwd` it starts in the
    /// window's folder when that exists on this computer (a container's
    /// workspace is mounted from here), else in the home directory: an SSH
    /// window's folder is a path on the remote host. Used by the self-update
    /// flow, whose in-place binary swap must target the local `fresh`, and by
    /// plugins' `createTerminal({ local: true })`.
    pub fn spawn_local_terminal_session(
        &mut self,
        cwd: Option<PathBuf>,
        persistent: bool,
        command_override: Option<Vec<String>>,
        extra_env: HashMap<String, String>,
    ) -> Option<TerminalId> {
        self.spawn_terminal_session_impl(cwd, persistent, command_override, extra_env, true)
    }

    /// Pick the `fresh-terminal-…` file stem for a new persistent terminal in
    /// `terminal_root`, avoiding any stem a *live* terminal in this window is
    /// already writing to.
    ///
    /// Terminal files are named after the terminal id, and ids restart at 0
    /// every editor run — but a restored terminal keeps the backing path it
    /// was saved with while taking a fresh id. Restore a workspace whose
    /// terminals were saved as `…-1` / `…-2` and the ids handed out are 0 / 1,
    /// so the next terminal the user opens is offered `…-1` — a file another,
    /// still-running terminal owns. Both would then stream into one file and
    /// the new terminal's scroll-back would show the other's history
    /// (fresh#2836). A `-<n>` disambiguator keeps them apart; the workspace
    /// persists the resolved path, so the name never has to be re-derivable.
    ///
    /// A stem left behind by a terminal that is *not* live (an earlier run, a
    /// crash) is reused as-is: the spawn opens it [`BackingMode::Fresh`] and
    /// truncates, so no stale scrollback survives and the files don't pile up.
    fn free_terminal_file_stem(
        &self,
        terminal_root: &std::path::Path,
        terminal_id: TerminalId,
    ) -> String {
        let base = format!("fresh-terminal-{}", terminal_id.0);
        let taken = |stem: &str| {
            let backing = terminal_root.join(format!("{stem}.txt"));
            let log = terminal_root.join(format!("{stem}.log"));
            self.terminal_backing_files
                .values()
                .chain(self.terminal_log_files.values())
                .any(|p| *p == backing || *p == log)
        };
        if !taken(&base) {
            return base;
        }
        // Bounded scan; the loop only runs while every candidate is owned by a
        // live terminal, and a window can't hold that many.
        (1..u32::MAX)
            .map(|n| format!("{base}-{n}"))
            .find(|stem| !taken(stem))
            .unwrap_or(base)
    }

    fn spawn_terminal_session_impl(
        &mut self,
        cwd: Option<PathBuf>,
        persistent: bool,
        command_override: Option<Vec<String>>,
        extra_env: HashMap<String, String>,
        force_local: bool,
    ) -> Option<TerminalId> {
        if self.refuse_terminal_spawn_if_blocked() {
            return None;
        }
        // **The PTY opens at the size it is shown at.** A new terminal opens in
        // the active split, so its grid is that pane's. A PTY opened at a
        // guess and resized a moment later let a quick program draw on the
        // guess: a screen it cleared at the guessed height, then grown to the
        // pane's, pulled a scroll-back line down and moved everything a row.
        // A terminal headed for a pane that does not exist yet (a new split,
        // the dock) starts from the screen's size and is resized on layout.
        let (cols, rows) = self
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.active_split())
            .and_then(|split| self.terminal_grid_in(split))
            .unwrap_or_else(|| self.get_terminal_dimensions());

        // Per-window async bridge — terminal output flows back through
        // the window that owns the PTY.
        let bridge = self.bridge.clone();
        self.terminal_manager.set_async_bridge(bridge);

        let working_dir = match cwd {
            Some(dir) => dir,
            None if force_local && !self.root.is_dir() => {
                dirs::home_dir().unwrap_or_else(|| self.root.clone())
            }
            None => self.root.clone(),
        };
        let terminal_root = self.resources.dir_context.terminal_dir_for(&working_dir);
        if let Err(e) = terminal_backing_fs().create_dir_all(terminal_root.as_host()) {
            tracing::warn!("Failed to create terminal directory: {}", e);
        }

        // Precompute paths using the next terminal ID so we capture
        // from the first byte. Ephemeral terminals get a per-spawn
        // suffix so there is no possibility of picking up scrollback
        // a previous run (with the same numeric terminal ID) wrote
        // to the same path.
        let predicted_terminal_id = self.terminal_manager.next_terminal_id();
        let name_stem = if persistent {
            self.free_terminal_file_stem(&terminal_root, predicted_terminal_id)
        } else {
            let nanos = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0);
            format!("fresh-terminal-eph-{}-{}", predicted_terminal_id.0, nanos)
        };
        let log_path = terminal_root.join(format!("{}.log", name_stem));
        let backing_path = terminal_root.join(format!("{}.txt", name_stem));
        self.terminal_backing_files
            .insert(predicted_terminal_id, backing_path.clone());

        // When the caller supplies an explicit argv, build a wrapper
        // that runs it *inside this session's backend* via the authority:
        // local runs it directly as the PTY child; a container authority
        // prepends `docker exec -it … <id>` so an agent terminal runs in the
        // container rather than on the host (see `Authority::terminal_command`).
        // Empty argv falls back to the interactive shell.
        //
        // `force_local` bypasses the window's authority so the command runs on
        // this host regardless of any remote backend (see `local_direct_wrapper`).
        let wrapper = match command_override {
            Some(argv) if !argv.is_empty() && force_local => local_direct_wrapper(&argv),
            Some(argv) if !argv.is_empty() => self.authority().terminal_command(&argv),
            _ if force_local => TerminalWrapper::host_shell()
                .with_user_shell_override(self.resources.config.terminal.shell.as_ref()),
            _ => self.resolved_terminal_wrapper(),
        };
        // A forced-local command must not inherit a remote authority's activated
        // env (venv/direnv living on another host); it runs on this host and
        // inherits this editor process's real environment instead.
        let (wrapper, env_delta) = if force_local {
            (wrapper, crate::services::env_provider::EnvDelta::default())
        } else {
            let wrapper = self.apply_remote_terminal_env(wrapper);
            let env_delta = self.terminal_env_delta(&wrapper);
            (wrapper, env_delta)
        };
        // Where a relaying wrapper's shell runs, as the user knows it.
        let place_label = self.authority().place_name().to_string();
        self.terminal_manager
            .set_program_resume(self.resources.config.terminal.resume_programs);
        match self.terminal_manager.spawn(
            cols,
            rows,
            Some(working_dir),
            Some(log_path.clone()),
            Some(backing_path.clone()),
            // A brand-new terminal: its transcripts start empty even if an
            // earlier run left files on these paths.
            crate::services::terminal::BackingMode::Fresh,
            wrapper,
            &place_label,
            env_delta,
            extra_env,
        ) {
            Ok(terminal_id) => {
                self.terminal_log_files.insert(terminal_id, log_path);
                // If the actual terminal id differs from the predicted one,
                // re-key the backing entry onto the real id — keeping the
                // *same* path, which is the one the manager's reader thread
                // is already streaming into.
                if terminal_id != predicted_terminal_id {
                    self.terminal_backing_files.remove(&predicted_terminal_id);
                    self.terminal_backing_files
                        .insert(terminal_id, backing_path);
                }
                if !persistent {
                    self.ephemeral_terminals.insert(terminal_id);
                }
                Some(terminal_id)
            }
            Err(e) => {
                self.set_status_message(
                    t!("terminal.failed_to_open", error = e.to_string()).to_string(),
                );
                tracing::error!("Failed to open terminal: {}", e);
                None
            }
        }
    }

    /// Whether this window's workspace trust is Blocked, which means no
    /// terminal may start in it (#3778). The PTY is spawned directly rather
    /// than through the authority's trust-gated spawners, so the integrated
    /// terminal checks the level itself. When Blocked, says so on the status
    /// bar and returns true. Restricted still allows the terminal: it runs
    /// the user's own shell, not repo-controlled code.
    pub(crate) fn refuse_terminal_spawn_if_blocked(&mut self) -> bool {
        if self.authority().workspace_trust.level()
            != crate::services::workspace_trust::TrustLevel::Blocked
        {
            return false;
        }
        tracing::info!("Refusing to start a terminal: workspace trust is Blocked");
        self.set_status_message(t!("terminal.blocked_by_trust").to_string());
        true
    }

    /// Create a buffer for a terminal session in this window, attached
    /// to the specified split. Mirrors the pre-migration body of
    /// `Editor::create_terminal_buffer_attached`.
    pub fn create_terminal_buffer_attached(
        &mut self,
        terminal_id: TerminalId,
        split_id: LeafId,
    ) -> BufferId {
        let buffer_id = self.alloc_buffer_id();
        let large_file_threshold = self.resources.config.editor.large_file_threshold_bytes as usize;

        // Rendered backing file for scrollback view (reuse if already
        // recorded by `spawn_terminal_session`).
        let backing_file = self
            .terminal_backing_files
            .get(&terminal_id)
            .cloned()
            .unwrap_or_else(|| {
                let root = self.resources.dir_context.terminal_dir_for(&self.root);
                if let Err(e) = terminal_backing_fs().create_dir_all(root.as_host()) {
                    tracing::warn!("Failed to create terminal directory: {}", e);
                }
                let stem = self.free_terminal_file_stem(&root, terminal_id);
                root.join(format!("{stem}.txt"))
            });

        // Ensure the file exists — but DON'T truncate if it already has
        // content. The PTY read loop may have already started writing
        // scrollback.
        if !terminal_backing_fs().exists(backing_file.as_host()) {
            if let Err(e) = terminal_backing_fs().write_file(backing_file.as_host(), &[]) {
                tracing::warn!("Failed to create terminal backing file: {}", e);
            }
        }

        self.terminal_backing_files
            .insert(terminal_id, backing_file.clone());

        let mut state = EditorState::new_with_path(
            large_file_threshold,
            terminal_backing_fs(),
            backing_file.clone(),
        );
        state.margins.configure_for_line_numbers(false);
        self.buffers
            .insert(buffer_id, state, crate::app::window::Backing::NoFile);

        // Virtual metadata so the tab shows "*Terminal N*" and LSP
        // stays off.
        let metadata = BufferMetadata::virtual_buffer(
            format!("*Terminal {}*", terminal_id.0),
            "terminal".into(),
            false,
        );
        self.buffer_metadata.insert(buffer_id, metadata);
        self.terminal_buffers
            .insert(buffer_id, TerminalBuffer::new_live(terminal_id));
        self.event_logs
            .insert(buffer_id, crate::model::event::EventLog::new());

        if let Some(view_states) = self.buffers.split_view_states_mut() {
            if let Some(view_state) = view_states.get_mut(&split_id) {
                view_state.add_buffer(buffer_id);
                // Terminal buffers grid-wrap: exact-column rows at the PTY
                // width so scroll-back lays out like the live grid
                // (fresh#2649). The width is filled in on scroll-back entry
                // / by the per-frame healer once the PTY reports its size.
                // Set on the terminal's own state below: `add_buffer` only
                // adds the tab, so `buffer_tab_state_mut()` here is still the
                // buffer the pane was showing, and writing it there wrapped
                // that document and hid it from global view toggles.
                // Disable line numbers + current-line highlight for the
                // terminal buffer's per-buffer view state so exiting
                // terminal mode doesn't suddenly add a gutter / row
                // highlight. The render path overwrites the buffer's
                // margin config every frame from this view-state flag,
                // so setting it here is required even though
                // `state.margins.configure_for_line_numbers(false)` was
                // already called above.
                let buf_state = view_state.ensure_buffer_state(buffer_id);
                buf_state.show_line_numbers = false;
                buf_state.highlight_current_line = false;
                buf_state.viewport.line_wrap_enabled = true;
                buf_state.viewport.grid_wrap = true;
                buf_state.viewport.wrap_indent = false;
            }
        }

        buffer_id
    }

    /// Plugin-facing terminal creation in this window. Handles all
    /// the variants the JS `editor.createTerminal` API exposes:
    ///
    /// - `direction = None`: attach the terminal as a new tab in the
    ///   window's active split (or seed a fresh split layout rooted
    ///   at the terminal if the window has never been activated and
    ///   therefore has no layout yet).
    /// - `direction = Some(dir)`: create a new horizontal/vertical
    ///   split off the active split and place the terminal there.
    ///   `ratio` controls the split's size (default 0.5). `focus`
    ///   controls whether the new split becomes the window's active
    ///   split.
    ///
    /// Returns `(terminal_id, buffer_id, created_split_id)` on
    /// success. `created_split_id` is `Some` when a split was created
    /// (either explicitly via `direction = Some` or implicitly when
    /// seeding a fresh layout in a never-activated window).
    pub fn create_plugin_terminal(
        &mut self,
        spec: PluginTerminalSpec,
    ) -> Result<(TerminalId, BufferId, Option<LeafId>), String> {
        let PluginTerminalSpec {
            cwd,
            direction,
            ratio,
            focus,
            persistent,
            command,
            title,
            env,
            local,
        } = spec;
        // Derive the auto-title from the command's executable name
        // (basename of argv[0]). The host writes this into the
        // terminal buffer's `BufferMetadata::name` so the tab reads
        // e.g. "python3" instead of "*Terminal N*" when the plugin
        // runs python3 directly. Explicit `title` overrides.
        let auto_title = command.as_ref().and_then(|argv| {
            argv.first().map(|cmd| {
                std::path::Path::new(cmd)
                    .file_name()
                    .and_then(|os| os.to_str())
                    .unwrap_or(cmd.as_str())
                    .to_string()
            })
        });
        let resolved_title = title.or(auto_title);
        // Only a window whose terminals run on another machine needs telling:
        // in one whose terminals run here anyway, the ordinary path is the
        // local one, and it keeps the activated env (venv/direnv/mise).
        let local = local && self.terminals_run_elsewhere();
        let marked_local = local;
        let terminal_id = if local {
            self.spawn_local_terminal_session(cwd, persistent, command, env)
        } else {
            self.spawn_terminal_session(cwd, persistent, command, env)
        }
        .ok_or_else(|| "Failed to spawn terminal".to_string())?;

        // Compute split-creation behaviour. The two cases (with /
        // without direction) diverge in whether we attach to the
        // active split as a new tab or create a fresh split off it.
        // The "never-activated, no layout yet" case is handled in
        // both branches by seeding a SplitManager rooted at the new
        // terminal buffer.
        let active_split = self.buffers.splits().map(|(mgr, _)| mgr.active_split());

        let (buffer_id, created_split_id) = if let Some(split_dir) = direction {
            let buffer_id = self.create_terminal_buffer_detached(terminal_id);
            match active_split {
                Some(parent) => {
                    let split_ratio = ratio.unwrap_or(0.5);
                    let line_numbers = self.resources.config.editor.line_numbers;
                    let highlight_current_line =
                        self.resources.config.editor.highlight_current_line;
                    let rulers = self.resources.config.editor.rulers.clone();
                    let terminal_width = self.terminal_width;
                    let terminal_height = self.terminal_height;
                    let split_result =
                        self.split_manager_mut()
                            .split_active(split_dir, buffer_id, split_ratio);
                    match split_result {
                        Ok(new_split_id) => {
                            let mut view_state = SplitViewState::with_buffer(
                                terminal_width,
                                terminal_height,
                                buffer_id,
                            );
                            // Terminal-dedicated splits never show
                            // line numbers or current-line highlight
                            // — the buffer is a PTY scrollback view,
                            // not source code. (Pre-fix the config
                            // default was applied, so a default-on
                            // line-numbers user saw `1 │ Python …`
                            // in every orchestrator agent split.)
                            // Other splits in the window aren't
                            // affected because each `SplitViewState`
                            // is independent.
                            let _ = line_numbers;
                            let _ = highlight_current_line;
                            view_state.buffer_tab_state_mut().apply_config_defaults(
                                crate::view::split::ViewConfigDefaults {
                                    line_numbers: false,
                                    highlight_current_line: false,
                                    line_wrap: false,
                                    wrap_indent: false,
                                    wrap_column: None,
                                    rulers,
                                    scroll_offset: 0,
                                },
                            );
                            // Terminal buffers grid-wrap at the PTY
                            // width (fresh#2649); the per-frame healer
                            // fills in the column count.
                            view_state.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
                            view_state.buffer_tab_state_mut().viewport.grid_wrap = true;
                            self.split_view_states_mut()
                                .insert(new_split_id, view_state);
                            if focus {
                                self.split_manager_mut().set_active_split(new_split_id);
                            }
                            (buffer_id, Some(new_split_id))
                        }
                        Err(e) => {
                            tracing::error!(
                                "Failed to create split for terminal: {e}; \
                                 falling back to attaching to active split"
                            );
                            // Graceful fallback: attach to the active
                            // split so the buffer isn't orphaned.
                            if let Some(view_state) = self
                                .buffers
                                .split_view_states_mut()
                                .and_then(|m| m.get_mut(&parent))
                            {
                                view_state.add_buffer(buffer_id);
                                view_state.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
                                view_state.buffer_tab_state_mut().viewport.grid_wrap = true;
                            }
                            self.set_active_buffer(buffer_id);
                            (buffer_id, None)
                        }
                    }
                }
                None => {
                    // Never-activated window with no layout — seed
                    // one rooted at the terminal buffer. First dive
                    // picks it up and the terminal is the active leaf.
                    let manager = crate::view::split::SplitManager::new(buffer_id);
                    let active_leaf = manager.active_split();
                    let mut view_states = std::collections::HashMap::new();
                    let mut vs = SplitViewState::with_buffer(
                        self.terminal_width,
                        self.terminal_height,
                        buffer_id,
                    );
                    vs.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
                    vs.buffer_tab_state_mut().viewport.grid_wrap = true;
                    view_states.insert(active_leaf, vs);
                    self.buffers.set_splits((manager, view_states));
                    (buffer_id, Some(active_leaf))
                }
            }
        } else {
            match active_split {
                Some(split_id) => {
                    let buffer_id = self.create_terminal_buffer_attached(terminal_id, split_id);
                    // Switch tabs to the terminal. Window-side
                    // mutation only — the editor-wide
                    // `buffer_activated` hook is fired by the
                    // Editor wrapper iff this window is the
                    // editor-active one.
                    self.set_active_buffer(buffer_id);
                    (buffer_id, None)
                }
                None => {
                    let buffer_id = self.create_terminal_buffer_detached(terminal_id);
                    let manager = crate::view::split::SplitManager::new(buffer_id);
                    let active_leaf = manager.active_split();
                    let mut view_states = std::collections::HashMap::new();
                    let mut vs = SplitViewState::with_buffer(
                        self.terminal_width,
                        self.terminal_height,
                        buffer_id,
                    );
                    vs.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
                    vs.buffer_tab_state_mut().viewport.grid_wrap = true;
                    view_states.insert(active_leaf, vs);
                    self.buffers.set_splits((manager, view_states));
                    (buffer_id, Some(active_leaf))
                }
            }
        };

        // Override the auto-generated `*Terminal N*` display name
        // when the plugin requested an explicit title (or one was
        // derived from `command[0]`). Disambiguates against other
        // terminals in this window using a `name (k)` suffix so two
        // simultaneous python3 sessions read as "python3" and
        // "python3 (2)" instead of colliding.
        if let Some(title) = resolved_title {
            let title = if marked_local {
                local_title(&title)
            } else {
                title
            };
            let final_name = self.disambiguate_terminal_title(&title, buffer_id);
            if let Some(meta) = self.buffer_metadata.get_mut(&buffer_id) {
                meta.display_name = final_name;
            }
            // Mark this tab as explicitly titled so foreground-process
            // auto-naming leaves it alone (an OSC title still overrides).
            self.terminal_explicit_titles.insert(buffer_id);
        } else if marked_local {
            // Auto-named: `sync_terminal_titles` keeps the suffix on every
            // name it derives; this is the name until it first does.
            if let Some(meta) = self.buffer_metadata.get_mut(&buffer_id) {
                meta.display_name = local_title(&meta.display_name);
            }
        }
        if marked_local {
            self.local_terminals.insert(buffer_id);
        }

        // When the new terminal ended up as this window's active buffer, focus
        // it as a live terminal so the grid renders immediately. The buffer was
        // inserted with `TerminalBuffer::new_live` (empty scrollback set), so
        // every split showing it is already live; we only need to put the
        // editor pane into the Terminal key context. Without this the renderer
        // would defer to the file-backed scrollback view (see
        // `render_terminal_splits`) until the next printable keystroke.
        // Mirrors `open_terminal_in_window`'s post-spawn focus.
        if self.active_buffer() == buffer_id {
            self.key_context = crate::input::keybindings::KeyContext::Terminal;
        }

        self.resize_visible_terminals();
        Ok((terminal_id, buffer_id, created_split_id))
    }

    /// Pick the next free `name (k)` variant of `desired` for this
    /// window's set of terminal buffers. `for_buffer` is the
    /// freshly-created buffer being titled — its own metadata is
    /// excluded from the scan so we don't collide with ourselves
    /// when callers pre-set it.
    ///
    /// Returns `desired` verbatim when no collision exists, otherwise
    /// `desired (2)`, `desired (3)`, … as needed.
    fn disambiguate_terminal_title(&self, desired: &str, for_buffer: BufferId) -> String {
        // Collect existing terminal-buffer display names that share
        // the desired prefix. Only inspect buffers that are actually
        // terminals — non-terminal buffers happen to use the same
        // metadata map but their names don't collide semantically.
        let used: std::collections::HashSet<&str> = self
            .terminal_buffers
            .keys()
            .filter(|bid| **bid != for_buffer)
            .filter_map(|bid| {
                self.buffer_metadata
                    .get(bid)
                    .map(|m| m.display_name.as_str())
            })
            .collect();
        if !used.contains(desired) {
            return desired.to_string();
        }
        // Linear scan from k=2 upward. Two simultaneous duplicates is
        // already rare; ten is unheard of, so the loop bound is fine.
        for k in 2..=1024 {
            let candidate = format!("{} ({})", desired, k);
            if !used.contains(candidate.as_str()) {
                return candidate;
            }
        }
        // Fall back to `desired (∞)` if for some reason 1024 names
        // are taken — still unique because the loop exhausted the
        // numeric variants we considered. Practically unreachable.
        format!("{} (n)", desired)
    }

    /// Give each terminal buffer its pane's colours, so its scrollback is
    /// drawn in the colours its live screen is (see
    /// [`crate::state::EditorState::base_colors`]). One with no terminal
    /// behind it any more (its process exited, or its host is away) is drawn
    /// as a new terminal would be.
    pub fn sync_terminal_colors(&mut self) {
        let own = self.resources.terminal_colors.get();
        let live = self.terminal_buffers.iter().map(|(buffer_id, tb)| {
            let colors = self.terminal_manager.get(tb.terminal_id).and_then(|h| {
                h.state
                    .lock()
                    .ok()
                    .map(|s| s.pane_colors().matched_to(&own))
            });
            (buffer_id, colors.unwrap_or(own))
        });
        let exited = self.exited_terminals.keys().map(|id| (id, own));
        for (buffer_id, colors) in live.chain(exited) {
            if let Some(state) = self.buffers.get_mut(buffer_id) {
                state.base_colors = Some(colors);
            }
        }
    }

    /// Refresh terminal buffers' tab titles, tmux-style. Runs every frame,
    /// but the expensive part — reading each terminal's foreground process
    /// group (`tcgetpgrp` + `/proc`) — is throttled to [`FG_POLL_INTERVAL`]
    /// and cached; the cached name is re-applied to the tab on every frame
    /// so the title is responsive to renders without re-running the syscall.
    ///
    /// The tab label **combines** two sources (see [`ShellPlace::tab_title`]):
    ///
    /// - **Foreground process name** — the command currently in the
    ///   terminal's foreground process group (e.g. `python3` while a REPL
    ///   runs, `bash` at the prompt). Mirrors tmux's
    ///   `#{pane_current_command}`; read on Linux, `None` elsewhere.
    /// - **OSC title** — what a program set via OSC 0/1/2 (e.g. a shell's
    ///   `user@host: ~/dir` prompt title, or vim's `file - VIM`).
    ///
    /// e.g. `python3 — root@host: ~/proj`. When only one is present that one
    /// is used; when neither is, the default `*Terminal N*` stands. A shell
    /// elsewhere (a container's, an SSH host's) is named for its place in
    /// the process's stead: here, only its client (`docker`, `ssh`) runs.
    ///
    /// [`ShellPlace::tab_title`]: crate::services::terminal::ShellPlace::tab_title
    ///
    /// Terminals with an explicit (plugin-/command-derived) title are left
    /// untouched — like a tmux manual rename, an intentional name opts out
    /// of auto-naming.
    ///
    /// Both parts are sanitized (control characters stripped, length capped)
    /// the same way as the host window title, and applied without the
    /// `name (k)` disambiguation used for plugin titles.
    pub fn sync_terminal_titles(&mut self) {
        // Gated by config: when off, tabs keep their static `*Terminal N*`
        // (or plugin) names. Clearing the cache lets a later enable start
        // fresh.
        if !self.config().editor.terminal_auto_title {
            self.terminal_fg_cache.clear();
            return;
        }

        // Refresh the foreground-name cache. A terminal is re-read when the
        // poll interval has elapsed, or eagerly while it has no cached name
        // yet (its first prompt may not have a foreground pgid the instant
        // it spawns, and renders are event-driven — so keep trying until it
        // resolves rather than waiting a full interval).
        let now = std::time::Instant::now();
        let interval_due = self
            .terminal_fg_poll_at
            .is_none_or(|last| now.duration_since(last) >= FG_POLL_INTERVAL);
        if interval_due {
            self.terminal_fg_poll_at = Some(now);
        }
        for (buffer_id, tb) in self.terminal_buffers.iter() {
            if self.terminal_explicit_titles.contains(buffer_id) {
                continue;
            }
            if !interval_due && self.terminal_fg_cache.contains_key(buffer_id) {
                continue;
            }
            let name = self
                .terminal_manager
                .get(tb.terminal_id)
                .and_then(|h| h.foreground_process_name())
                .map(|n| crate::services::terminal_title::sanitize_title(&n))
                .filter(|n| !n.is_empty());
            match name {
                Some(n) => {
                    self.terminal_fg_cache.insert(*buffer_id, n);
                }
                None => {
                    self.terminal_fg_cache.remove(buffer_id);
                }
            }
        }

        // Apply a title to every (non-explicit) terminal tab every frame,
        // combining the cached foreground name with the current OSC title.
        // Snapshot first so the mutable `buffer_metadata` borrow doesn't
        // overlap the immutable reads above.
        let mut updates: Vec<(BufferId, String)> = Vec::new();
        for (buffer_id, tb) in self.terminal_buffers.iter() {
            if self.terminal_explicit_titles.contains(buffer_id) {
                continue;
            }
            let name = self
                .auto_terminal_title(*buffer_id, tb.terminal_id)
                .unwrap_or_else(|| format!("*Terminal {}*", tb.terminal_id.0));
            let name = if self.local_terminals.contains(buffer_id) && self.terminals_run_elsewhere()
            {
                local_title(&name)
            } else {
                name
            };
            updates.push((*buffer_id, name));
        }

        for (buffer_id, title) in updates {
            if let Some(meta) = self.buffer_metadata.get_mut(&buffer_id) {
                if meta.display_name != title {
                    meta.display_name = title;
                }
            }
        }
    }

    /// The automatic tab title of the terminal `terminal_id` in buffer
    /// `buffer_id`: what runs (its cached foreground process, or its shell's
    /// place) with the title its program set, as
    /// [`crate::services::terminal::ShellPlace::tab_title`] combines them;
    /// `None` when nothing is known.
    pub(crate) fn auto_terminal_title(
        &self,
        buffer_id: BufferId,
        terminal_id: TerminalId,
    ) -> Option<String> {
        let handle = self.terminal_manager.get(terminal_id)?;
        let osc = handle.state.lock().ok().and_then(|state| {
            let sanitized = crate::services::terminal_title::sanitize_title(state.title());
            (!sanitized.is_empty()).then_some(sanitized)
        });
        handle.place().tab_title(
            self.terminal_fg_cache.get(&buffer_id).map(String::as_str),
            osc.as_deref(),
        )
    }

    /// Open a new terminal in this window: spawn the PTY, create
    /// the buffer, attach to the active split, switch this window's
    /// active buffer to it, enable terminal mode, and resize the PTY
    /// to match the split's content area. Returns `(terminal_id,
    /// buffer_id)` on success.
    ///
    /// Editor-wide effects (the `buffer_activated` plugin hook, the
    /// status-bar exit-key message) are NOT fired here — that's the
    /// caller's responsibility, gated on whether this window is the
    /// editor-active one. See `Editor::open_terminal` for the
    /// active-window wrapper that does both.
    pub fn open_terminal_in_window(&mut self) -> Option<(TerminalId, BufferId)> {
        // `None` command override — `Open Terminal` always spawns the
        // user's shell, never a one-off command. Plugin-driven
        // terminals route through `create_plugin_terminal` instead.
        let terminal_id = self.spawn_terminal_session(None, true, None, HashMap::new())?;
        let split_id = self
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.active_split())
            .expect("window must have a populated split layout");
        let buffer_id = self.create_terminal_buffer_attached(terminal_id, split_id);
        // Window-side activation: per-window mutation only — the
        // editor-wide plugin hook fires in the Editor wrapper.
        self.set_active_buffer(buffer_id);
        // Live by default (empty scrollback set); focus the terminal pane.
        self.key_context = crate::input::keybindings::KeyContext::Terminal;
        self.resize_visible_terminals();
        Some((terminal_id, buffer_id))
    }

    /// Open a **local** terminal running `argv` (bypassing this window's
    /// authority), attached as a tab in the active split and named `title`.
    /// Used by the self-update flow so the updater always runs where the
    /// `fresh` binary lives, even when the window is attached to a remote
    /// authority. Mirrors [`Self::open_terminal_in_window`] but forces local
    /// execution and an explicit command + title.
    pub fn open_local_command_terminal(
        &mut self,
        argv: Vec<String>,
        title: String,
    ) -> Option<(TerminalId, BufferId)> {
        let terminal_id =
            self.spawn_local_terminal_session(None, true, Some(argv), HashMap::new())?;
        let split_id = self
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.active_split())
            .expect("window must have a populated split layout");
        let buffer_id = self.create_terminal_buffer_attached(terminal_id, split_id);
        if let Some(meta) = self.buffer_metadata.get_mut(&buffer_id) {
            meta.display_name = title;
        }
        self.set_active_buffer(buffer_id);
        self.key_context = crate::input::keybindings::KeyContext::Terminal;
        self.resize_visible_terminals();
        Some((terminal_id, buffer_id))
    }

    /// Create a buffer for a terminal session in this window without
    /// attaching to any split (used during session restore).
    pub fn create_terminal_buffer_detached(&mut self, terminal_id: TerminalId) -> BufferId {
        let buffer_id = self.alloc_buffer_id();
        let large_file_threshold = self.resources.config.editor.large_file_threshold_bytes as usize;

        let backing_file = self
            .terminal_backing_files
            .get(&terminal_id)
            .cloned()
            .unwrap_or_else(|| {
                let root = self.resources.dir_context.terminal_dir_for(&self.root);
                if let Err(e) = terminal_backing_fs().create_dir_all(root.as_host()) {
                    tracing::warn!("Failed to create terminal directory: {}", e);
                }
                let stem = self.free_terminal_file_stem(&root, terminal_id);
                root.join(format!("{stem}.txt"))
            });

        if !terminal_backing_fs().exists(backing_file.as_host()) {
            if let Err(e) = terminal_backing_fs().write_file(backing_file.as_host(), &[]) {
                tracing::warn!("Failed to create terminal backing file: {}", e);
            }
        }

        let mut state = EditorState::new_with_path(
            large_file_threshold,
            terminal_backing_fs(),
            backing_file.clone(),
        );
        state.margins.configure_for_line_numbers(false);
        self.buffers
            .insert(buffer_id, state, crate::app::window::Backing::NoFile);

        let metadata = BufferMetadata::virtual_buffer(
            format!("*Terminal {}*", terminal_id.0),
            "terminal".into(),
            false,
        );
        self.buffer_metadata.insert(buffer_id, metadata);
        self.terminal_buffers
            .insert(buffer_id, TerminalBuffer::new_live(terminal_id));
        self.event_logs
            .insert(buffer_id, crate::model::event::EventLog::new());

        buffer_id
    }

    /// The terminal the user interacted with most recently: the latest
    /// split in the focus LRU whose current buffer is a terminal. Falls
    /// back to the newest open terminal when no split currently shows
    /// one (e.g. the terminal sits in a background tab), and `None`
    /// when the window has no terminals at all.
    pub fn last_focused_terminal(&self) -> Option<TerminalId> {
        if let Some((mgr, vs_map)) = self.buffers.splits() {
            // The terminal a pane *shows*: a pane showing a group has its
            // buffer tab behind the group, and that is not what the user
            // was last looking at.
            let terminal_of_leaf = |leaf: LeafId| {
                vs_map
                    .get(&leaf)
                    .and_then(|vs| vs.shown_buffer())
                    .and_then(|buffer_id| self.terminal_buffers.get(&buffer_id))
                    .map(|tb| tb.terminal_id)
            };
            if let Some(leaf) = mgr.last_focused_where(|leaf| terminal_of_leaf(leaf).is_some()) {
                return terminal_of_leaf(leaf);
            }
        }
        self.terminal_buffers
            .values()
            .map(|tb| tb.terminal_id)
            .max_by_key(|t| t.0)
    }

    /// Respawn this window's dead embedded terminals through its *current*
    /// authority, reusing each terminal's backing/log files so scrollback
    /// continues across the gap.
    ///
    /// Called after a live remote reconnect re-points the window's authority
    /// (`Editor::set_session_authority`): the embedded `ssh -t` PTYs died with
    /// the carrier (a separate channel from the agent connection, which has its
    /// own auto-reconnect), so without this they'd sit dead until manually
    /// reopened. Each respawn re-runs the terminal's stored launch/resume argv
    /// through `Authority::terminal_command`, so the new PTY runs on the remote
    /// backend by construction — never the local host.
    ///
    /// `include_live` is `false` on a reconnect, where the PTYs died with the
    /// carrier, and `true` on an authority change, where they are alive on the
    /// machine the window just left. Terminal ids change on respawn,
    /// so every terminal-id-keyed entry (buffer→terminal binding, backing/log
    /// files, launch/resume commands, ephemeral marker) is remapped to the new
    /// id and the dead handle is torn down.
    ///
    /// Returns how many terminals were respawned.
    pub fn respawn_terminals_through_authority(&mut self, include_live: bool) -> usize {
        // Snapshot the (buffer, old terminal id) pairs up front — the loop
        // mutates `terminal_buffers` as it remaps ids.
        let bindings: Vec<(BufferId, TerminalId)> = self
            .terminal_buffers
            .iter()
            .map(|(b, tb)| (*b, tb.terminal_id))
            .collect();

        let mut revived = 0usize;
        for (buffer_id, old_id) in bindings {
            // A terminal on this computer neither died with the remote's
            // carrier nor belongs on the window's new authority.
            if self.local_terminals.contains(&buffer_id) {
                continue;
            }
            let handle = self.terminal_manager.get(old_id);
            if !include_live && handle.is_some_and(|h| h.is_alive()) {
                continue;
            }

            // Size + cwd carry over from the dead handle (so the reborn PTY
            // matches the split), falling back to the window's dimensions.
            let (cols, rows) = handle
                .map(|h| h.size())
                .unwrap_or_else(|| self.get_terminal_dimensions());
            let cwd = handle.and_then(|h| h.cwd());

            // Reuse the same backing/log files so the new PTY appends to the
            // existing scrollback rather than starting blank.
            let backing_path = self.terminal_backing_files.get(&old_id).cloned();
            let log_path = self.terminal_log_files.get(&old_id).cloned();

            let agent_resume = self.terminal_agent_resume.get(&old_id).cloned();
            let launch_argv = self.terminal_commands.get(&old_id).cloned();
            let ephemeral = self.ephemeral_terminals.contains(&old_id);
            let script_access = self.terminal_has_script_access(old_id);

            let spawn = RespawnSpec {
                old_id,
                cols,
                rows,
                cwd,
                backing_path,
                log_path,
                agent_resume,
                launch_argv,
                ephemeral,
                script_access,
            };
            match self.respawn_terminal_pty(buffer_id, spawn) {
                Some(_) => revived += 1,
                None => continue,
            }
        }

        // Size the freshly-spawned PTYs to their splits' content areas.
        self.resize_visible_terminals();

        revived
    }

    /// Spawn a replacement PTY for `buffer_id`'s dead terminal and re-key every
    /// terminal-id-keyed entry onto the new id.
    ///
    /// The single respawn primitive behind both the remote-reconnect sweep
    /// (`respawn_terminals_through_authority`) and the user-driven per-buffer
    /// restart (`restart_terminal_buffer`), so the two can never drift on argv
    /// precedence, scrollback reuse, or id remapping. Argv is composed through
    /// the window's *current* authority, so the reborn PTY always runs inside
    /// the session's backend — except a terminal opened on this computer
    /// (`local_terminals`), which is restarted here.
    ///
    /// Returns the new terminal id, or `None` when the spawn failed (logged;
    /// the old handle is left in place for the caller to report on).
    fn respawn_terminal_pty(
        &mut self,
        buffer_id: BufferId,
        spec: RespawnSpec,
    ) -> Option<TerminalId> {
        // The window's bridge may be unset on a window restored without ever
        // spawning through `spawn_terminal_session_impl`; setting it is idempotent.
        let bridge = self.bridge.clone();
        self.terminal_manager.set_async_bridge(bridge);

        if self.refuse_terminal_spawn_if_blocked() {
            return None;
        }

        let (_, spawn_argv) = self.agent_start(
            spec.old_id,
            spec.agent_resume.as_ref(),
            spec.launch_argv.as_ref(),
            spec.cwd.as_deref(),
        );
        // A terminal opened on this computer (`createTerminal({ local })`)
        // is restarted here too, as `spawn_local_terminal_session` started it.
        let local = self.local_terminals.contains(&buffer_id);
        let (wrapper, env_delta) = if local {
            let wrapper = match spawn_argv {
                Some(argv) if !argv.is_empty() => local_direct_wrapper(argv),
                _ => TerminalWrapper::host_shell()
                    .with_user_shell_override(self.resources.config.terminal.shell.as_ref()),
            };
            (wrapper, crate::services::env_provider::EnvDelta::default())
        } else {
            let wrapper = match spawn_argv {
                Some(argv) => self.authority().terminal_command(argv),
                None => self.resolved_terminal_wrapper(),
            };
            let wrapper = self.apply_remote_terminal_env(wrapper);
            let env_delta = self.terminal_env_delta(&wrapper);
            (wrapper, env_delta)
        };

        // An agent that was granted editor control keeps it across the
        // respawn: the reborn child gets a freshly-minted token bound to this
        // window, since the one its predecessor carried died with that PTY.
        // Only when the reborn child runs here — the same question the spawn
        // paths ask, with the same two answers: a terminal opened `local` is
        // restarted here, any other follows the window's authority.
        let extra_env = if spec.script_access {
            self.remint_terminal_script_env(spec.old_id, local || !self.terminals_run_elsewhere())
        } else {
            HashMap::new()
        };

        // Where a relaying wrapper's shell runs, as the user knows it.
        let place_label = self.authority().place_name().to_string();
        self.terminal_manager
            .set_program_resume(self.resources.config.terminal.resume_programs);
        let new_id = match self.terminal_manager.spawn(
            spec.cols,
            spec.rows,
            spec.cwd,
            spec.log_path.clone(),
            spec.backing_path.clone(),
            // Same terminal reborn: append to its existing transcript rather
            // than blanking the scrollback the user still has on screen.
            crate::services::terminal::BackingMode::Continue,
            wrapper,
            &place_label,
            env_delta,
            extra_env,
        ) {
            Ok(id) => id,
            Err(e) => {
                tracing::warn!("failed to respawn terminal {:?}: {}", spec.old_id, e);
                return None;
            }
        };

        // The dead PTY's handle is now superseded — tear it down. Guarded on
        // the ids differing: a terminal restored as already-exited holds an id
        // the manager never had, so the allocator can hand that very id back
        // to the spawn above — and an unguarded close would kill the terminal
        // we just started.
        if new_id != spec.old_id {
            self.terminal_manager.close(spec.old_id);
        }

        // Re-key every terminal-id-keyed entry onto the reborn terminal. The
        // values come from the caller's spec rather than the maps, so this is
        // correct even when the exit path already dropped the old entries.
        self.rekey_terminal_script_token(spec.old_id, new_id);
        if new_id != spec.old_id {
            self.terminal_backing_files.remove(&spec.old_id);
            self.terminal_log_files.remove(&spec.old_id);
            self.terminal_commands.remove(&spec.old_id);
            self.terminal_agent_resume.remove(&spec.old_id);
            self.ephemeral_terminals.remove(&spec.old_id);
        }
        if let Some(p) = spec.backing_path {
            self.terminal_backing_files.insert(new_id, p);
        }
        if let Some(p) = spec.log_path {
            self.terminal_log_files.insert(new_id, p);
        }
        if let Some(c) = spec.launch_argv {
            self.terminal_commands.insert(new_id, c);
        }
        // Kept whatever this start chose, so a later one can still resume.
        if let Some(r) = spec.agent_resume {
            self.terminal_agent_resume.insert(new_id, r);
        }
        if spec.ephemeral {
            self.ephemeral_terminals.insert(new_id);
        }

        // Point the buffer at the reborn PTY, preserving its remembered
        // per-split live/scrollback modes when the binding still exists (the
        // reconnect path) and seeding a live one when it doesn't (restart,
        // where the exit path dropped it).
        match self.terminal_buffers.get_mut(&buffer_id) {
            Some(tb) => tb.terminal_id = new_id,
            None => {
                self.terminal_buffers
                    .insert(buffer_id, TerminalBuffer::new_live(new_id));
            }
        }

        Some(new_id)
    }

    /// Mark a freshly-spawned terminal as a restorable *session* terminal:
    /// record the argv to re-run on restore, and the agent-resume argv that
    /// supersedes it when present.
    ///
    /// The single writer for both maps, shared by every path that spawns an
    /// agent — `create_window_with_terminal` (agent in its own new window) and
    /// the plugin `createTerminal` (agent into an existing window). They used
    /// to differ: only the former recorded anything, so an agent started in the
    /// current workspace was invisible to workspace save *and* came back as a
    /// bare shell when restarted.
    ///
    /// An empty `command` is recorded deliberately — an empty-vec entry is the
    /// plain-shell marker that distinguishes "a session terminal running the
    /// user's shell" from a throwaway ephemeral, and workspace capture keys on
    /// its presence. An empty `resume` records nothing: there is no such thing
    /// as resuming into a shell.
    pub fn mark_terminal_restorable(
        &mut self,
        terminal_id: TerminalId,
        command: Option<Vec<String>>,
        agent_resume: Option<crate::workspace::AgentResume>,
    ) {
        if let Some(argv) = command {
            self.terminal_commands.insert(terminal_id, argv);
        }
        if let Some(record) = agent_resume {
            self.terminal_agent_resume.insert(terminal_id, record);
        }
    }

    /// The exited-terminal record for `buffer_id`, if its process has quit and
    /// the buffer is sitting in read-only scrollback awaiting a restart.
    ///
    /// `None` while the terminal is live — the restart affordances (palette
    /// command, status-bar indicator) key off this, so a running agent is
    /// never offered a restart that would kill it.
    pub fn exited_terminal(&self, buffer_id: BufferId) -> Option<&ExitedTerminal> {
        self.exited_terminals.get(&buffer_id)
    }

    /// Restart the terminal process behind `buffer_id` in place, rejoining the
    /// agent conversation when the terminal carries a resume spec.
    ///
    /// This is the per-buffer counterpart to what a workspace restore does for
    /// a whole window: same argv precedence (agent-resume → launch command →
    /// plain shell), same authority wrapper, same reuse of the backing/log
    /// files so the transcript continues below the `[Terminal process exited]`
    /// marker rather than starting blank.
    ///
    /// Returns the new terminal id. `None` when the buffer has no exited
    /// terminal (never was one, still live, or already restarted) or the
    /// respawn failed.
    pub fn restart_terminal_buffer(&mut self, buffer_id: BufferId) -> Option<TerminalId> {
        // Take the record up front: a failed respawn must not leave a stale
        // entry claiming a restart is still available, and a successful one
        // has no dead terminal left to describe.
        let exited = self.exited_terminals.remove(&buffer_id)?;

        // What it runs is decided as on restore (`Window::agent_start`).
        let spec = RespawnSpec {
            old_id: exited.terminal_id,
            cols: exited.cols,
            rows: exited.rows,
            cwd: exited.cwd.clone(),
            backing_path: exited.backing_path.clone(),
            log_path: exited.log_path.clone(),
            agent_resume: exited.agent_resume.clone(),
            launch_argv: exited.command.clone(),
            ephemeral: exited.ephemeral,
            script_access: exited.script_access,
        };
        let Some(new_id) = self.respawn_terminal_pty(buffer_id, spec) else {
            // Put the record back so the user can retry the restart.
            self.exited_terminals.insert(buffer_id, exited);
            return None;
        };

        // The exit path froze every split showing this buffer into read-only
        // scrollback; hand them all back to the live grid. `new_live` already
        // cleared the per-split modes, so this only has to undo the buffer's
        // read-only editing state and re-arm the viewport.
        if let Some(state) = self.buffers.get_mut(&buffer_id) {
            state.margins.configure_for_line_numbers(false);
            state.buffer.set_modified(false);
        }

        // Drop the "(exited)" marker the exit path put on the tab. An
        // explicitly-titled tab gets its name back verbatim; an auto-named one
        // is handed back to `sync_terminal_titles`, which re-derives it from
        // the reborn process on the next frame.
        match exited.title {
            Some(title) => {
                if let Some(meta) = self.buffer_metadata.get_mut(&buffer_id) {
                    meta.display_name = title;
                }
            }
            None => {
                self.terminal_explicit_titles.remove(&buffer_id);
            }
        }

        Some(new_id)
    }
}

/// Inputs for one PTY respawn — see [`Window::respawn_terminal_pty`]. Grouped
/// into a struct so the two callers can't transpose the several optional
/// paths and argv vectors.
struct RespawnSpec {
    old_id: TerminalId,
    cols: u16,
    rows: u16,
    cwd: Option<PathBuf>,
    backing_path: Option<PathBuf>,
    log_path: Option<PathBuf>,
    agent_resume: Option<crate::workspace::AgentResume>,
    launch_argv: Option<Vec<String>>,
    ephemeral: bool,
    /// Whether the terminal being reborn held a script capability token. The
    /// reborn child is minted a new one (see
    /// [`Window::remint_terminal_script_env`]) rather than inheriting the dead
    /// one's, which it could not see anyway.
    script_access: bool,
}

impl Editor {
    /// Spawn a new PTY-backed terminal session in the active window
    /// using its `root` as cwd. Editor-side thin wrapper; per-window
    /// body lives in `Window::spawn_terminal_session`.
    ///
    /// Used by `open_terminal` (regular spawn into the active split)
    /// and by `Action::OpenTerminalInDock` (which needs the buffer
    /// id *before* it has a split to attach to, so the dock leaf can
    /// be seeded with the terminal directly rather than with a
    /// placeholder buffer that would linger as a phantom tab).
    pub(crate) fn spawn_terminal_session(&mut self) -> Option<TerminalId> {
        // No command override — see comment on `Window::open_terminal_in_window`.
        self.active_window_mut()
            .spawn_terminal_session(None, true, None, HashMap::new())
    }

    /// Open a new terminal in the active window's current split, fire
    /// the editor-wide `buffer_activated` plugin hook, and post a
    /// status-bar message with the terminal-mode exit key.
    ///
    /// Window-side body lives in `Window::open_terminal_in_window`;
    /// this router adds only the cross-cutting effects that require
    /// editor-level state (the plugin hook + status message).
    /// Launch an interactive self-update in a **local** terminal buffer and
    /// point the status-bar indicator at it. See [`start_self_update_with`].
    ///
    /// [`start_self_update_with`]: Self::start_self_update_with
    pub fn start_self_update(&mut self) {
        self.start_self_update_with(None);
    }

    /// Run the update in "download only" mode: fetch and verify the release
    /// package, then stop and print the install command against the file on
    /// disk. The middle rung — the network half is done, the root half is the
    /// user's.
    pub fn start_self_update_download_only(&mut self) {
        self.start_self_update_with(Some("--download-only"));
    }

    /// Run the update in "show me the command" mode: nothing is fetched and
    /// nothing is written: it names the commands and stops, for a user who
    /// wants to read before anything happens.
    pub fn start_self_update_print_command(&mut self) {
        self.start_self_update_with(Some("--print-command"));
    }

    /// Launch `fresh --cmd update --yes` (plus `--print-command` when
    /// `print_command`) as a local PTY child — never through the window's
    /// authority — so the binary that gets updated is the one actually running.
    ///
    /// The PTY is what makes a one-step update possible: `sudo` can prompt for a
    /// password right in this buffer, so a `.deb`/`.rpm` install finishes here
    /// rather than being handed back to the user as a chore. Completion is
    /// reported via `TerminalExited` (see `handle`/`finish_self_update`), which
    /// moves the indicator to its `Succeeded`/`ActionRequired`/`Failed` state.
    pub fn start_self_update_with(&mut self, mode_flag: Option<&str>) {
        let exe = match std::env::current_exe() {
            Ok(p) => p,
            Err(e) => {
                tracing::error!("cannot find current exe for self-update: {e}");
                self.finish_self_update(None);
                return;
            }
        };
        let mut argv = vec![
            exe.to_string_lossy().into_owned(),
            "--cmd".to_string(),
            "update".to_string(),
            "--yes".to_string(),
        ];
        if let Some(flag) = mode_flag {
            argv.push(flag.to_string());
        }
        let title = t!("update.terminal_title").to_string();
        let window = self.active_window.clone();
        let Some((terminal_id, buffer_id)) = self
            .active_window_mut()
            .open_local_command_terminal(argv, title)
        else {
            self.finish_self_update(None);
            return;
        };
        self.begin_self_update(terminal_id, window, buffer_id);

        // Editor-wide: announce the focus change, matching `open_terminal`.
        self.announce_focus();
    }

    /// Size the active window's visible terminal PTYs to their panes — as
    /// the grid is *now*, laid out before the window reads it.
    ///
    /// The editor-side counterpart of `Window::resize_visible_terminals`,
    /// for the callers that have just changed the grid (a dock split
    /// created, a terminal split opened, a window dived into) and cannot
    /// wait for the frame that would place the new pane: the window's
    /// retained rects are refreshed with one `layout_only` of the frame
    /// first (`refresh_pane_rects`), then read.
    pub(crate) fn resize_visible_terminals(&mut self) {
        self.resize_window_terminals(self.active_window.clone());
    }

    /// [`Self::resize_visible_terminals`] for `window`, active or not: the
    /// active window's panes are placed off the frame, another window's off
    /// one offscreen layout of its own grid — the same two ways the layout
    /// funnel places them — and then its visible PTYs are sized to them.
    pub(crate) fn resize_window_terminals(&mut self, window: fresh_core::WindowId) {
        if window == self.active_window {
            self.refresh_pane_rects();
        } else if let Some(w) = self.windows.get_mut(&window) {
            w.layout_panes_offscreen();
        }
        if let Some(w) = self.windows.get_mut(&window) {
            w.resize_visible_terminals();
        }
    }

    pub fn open_terminal(&mut self) {
        let Some((terminal_id, buffer_id)) = self.active_window_mut().open_terminal_in_window()
        else {
            return;
        };

        // Editor-wide: announce the focus change to plugins.
        self.announce_focus();

        // Status bar with the terminal-mode exit key. Looked up here
        // (not in Window) because the keybinding resolver is shared
        // editor state read through the `Arc<RwLock<…>>`.
        let exit_key = self
            .keybindings
            .read()
            .unwrap()
            .find_keybinding_for_action(
                "terminal_escape",
                crate::input::keybindings::KeyContext::Terminal,
            )
            .unwrap_or_else(|| "Ctrl+Space".to_string());
        self.set_status_message(
            t!("terminal.opened", id = terminal_id.0, exit_key = exit_key).to_string(),
        );
        tracing::info!(
            "Opened terminal {:?} with buffer {:?}",
            terminal_id,
            buffer_id
        );
    }

    /// Open a new terminal in a fresh split created from the active pane.
    ///
    /// `SplitDirection::Vertical` places the terminal in a pane to the
    /// right; `SplitDirection::Horizontal` places it below. Unlike
    /// `open_terminal` (which attaches a terminal tab to the *current*
    /// split), this seeds a brand-new split leaf with the terminal buffer
    /// directly — mirroring `Action::OpenTerminalInDock` — so the new pane
    /// shows only the terminal, with no phantom tab carrying the
    /// previously-active buffer.
    pub fn open_terminal_split(&mut self, direction: crate::model::event::SplitDirection) {
        // Splitting the layout is a commitment gesture for any preview tab.
        // Promote before touching the split tree so the "preview is anchored
        // to a single split" invariant holds across the operation (mirrors
        // `split_pane_impl`).
        self.active_window_mut().promote_current_preview();

        // Spawn the PTY first so we have a real terminal buffer to seed the
        // new leaf with — otherwise the leaf would carry the user's
        // previously-active buffer as a placeholder that would linger as a
        // phantom tab.
        let Some(terminal_id) = self.spawn_terminal_session() else {
            return;
        };
        let buffer_id = self.create_terminal_buffer_detached(terminal_id);

        // Split the active pane, placing the new terminal leaf after
        // (right for Vertical, below for Horizontal).
        let new_leaf = self
            .active_window_mut()
            .split_manager_mut()
            .split_active(direction, buffer_id, 0.5);
        let new_leaf = match new_leaf {
            Ok(leaf) => leaf,
            Err(e) => {
                self.set_status_message(t!("split.error", error = e.to_string()).to_string());
                return;
            }
        };

        let mut view_state =
            SplitViewState::with_buffer(self.terminal_width, self.terminal_height, buffer_id);
        // Terminal-dedicated splits never show line numbers or current-line
        // highlight (mirrors the dock + plugin-terminal split setup).
        view_state.buffer_tab_state_mut().apply_config_defaults(
            crate::view::split::ViewConfigDefaults {
                line_numbers: false,
                highlight_current_line: false,
                line_wrap: self.active_window().resolve_line_wrap_for_buffer(buffer_id),
                wrap_indent: self.config.editor.wrap_indent,
                wrap_column: self
                    .active_window()
                    .resolve_wrap_column_for_buffer(buffer_id),
                rulers: self.config.editor.rulers.clone(),
                scroll_offset: 0,
            },
        );
        // Terminals grid-wrap at the PTY width (fresh#2649).
        view_state.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
        view_state.buffer_tab_state_mut().viewport.grid_wrap = true;
        view_state.buffer_tab_state_mut().viewport.wrap_indent = false;

        self.active_window_mut()
            .split_view_states_mut()
            .insert(new_leaf, view_state);
        self.active_window_mut()
            .split_manager_mut()
            .set_active_split(new_leaf);

        // Mirror open_terminal's post-attach bookkeeping. The new terminal was
        // inserted with `TerminalBuffer::new_live` (empty scrollback set), so it
        // is live in this new split; other splits keep their own per-split
        // mode, so closing this split later restores them correctly (#2485).
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Terminal;
        self.resize_visible_terminals();

        // A new split changes every sibling pane's size. Reflow through the
        // single layout funnel so existing terminals fit their new panes.
        self.relayout();

        // Editor-wide: announce the focus change to plugins.
        self.announce_focus();

        let exit_key = self
            .keybindings
            .read()
            .unwrap()
            .find_keybinding_for_action(
                "terminal_escape",
                crate::input::keybindings::KeyContext::Terminal,
            )
            .unwrap_or_else(|| "Ctrl+Space".to_string());
        self.set_status_message(
            t!("terminal.opened", id = terminal_id.0, exit_key = exit_key).to_string(),
        );
        tracing::info!(
            "Opened terminal {:?} into new split leaf {:?} (buffer {:?})",
            terminal_id,
            new_leaf,
            buffer_id
        );
    }

    /// Editor-side thin wrapper. Delegates to the active window's
    /// `Window::create_terminal_buffer_detached` (used during session
    /// restore by `input.rs`).
    pub(crate) fn create_terminal_buffer_detached(&mut self, terminal_id: TerminalId) -> BufferId {
        self.active_window_mut()
            .create_terminal_buffer_detached(terminal_id)
    }

    /// Close the current terminal (if viewing a terminal buffer)
    pub fn close_terminal(&mut self) {
        let buffer_id = self.active_buffer();

        if let Some(terminal_id) = self.active_window().get_terminal_id(buffer_id) {
            // Close the terminal
            self.active_window_mut().terminal_manager.close(terminal_id);
            self.active_window_mut().terminal_buffers.remove(&buffer_id);
            self.active_window_mut()
                .ephemeral_terminals
                .remove(&terminal_id);

            // Clean up backing/rendering file
            let backing_file = self
                .active_window_mut()
                .terminal_backing_files
                .remove(&terminal_id);
            if let Some(ref path) = backing_file {
                // Best-effort cleanup of temporary terminal files.
                #[allow(clippy::let_underscore_must_use)]
                let _ = terminal_backing_fs().remove_file(path.as_host());
            }
            // Clean up raw log file
            if let Some(log_file) = self
                .active_window_mut()
                .terminal_log_files
                .remove(&terminal_id)
            {
                if backing_file.as_ref() != Some(&log_file) {
                    // Best-effort cleanup of temporary terminal files.
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = terminal_backing_fs().remove_file(log_file.as_host());
                }
            }

            // Leave the terminal key context; closing the buffer re-syncs the
            // context from whatever becomes active next.
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;

            // Close the buffer
            if let Err(e) = self.close_buffer(buffer_id) {
                tracing::warn!("Failed to close terminal buffer: {}", e);
            }

            self.set_status_message(t!("terminal.closed", id = terminal_id.0).to_string());
        } else {
            self.set_status_message(t!("status.not_viewing_terminal").to_string());
        }
    }

    /// Send the current selection (or the cursor's line when nothing is
    /// selected) to the most recently focused terminal, terminated with
    /// a newline so shells/REPLs execute it — the "Run Selected Text In
    /// Active Terminal" workflow from VS Code (issue #1871). The
    /// terminal is then focused (jumping to its split or bringing its
    /// tab forward) in terminal mode, so the user lands at the prompt.
    pub fn send_selection_to_terminal(&mut self) {
        // Only meaningful from an editor buffer; a terminal buffer has
        // no text selection to send.
        if self
            .active_window()
            .is_terminal_buffer(self.active_buffer())
        {
            return;
        }

        let Some(terminal_id) = self.active_window().last_focused_terminal() else {
            self.set_status_message(t!("terminal.no_terminal_open").to_string());
            return;
        };

        let text = self.selection_or_cursor_line_text();

        // Same normalization as the terminal paste path (CRLF/CR →
        // LF), plus a terminating newline so the last line runs.
        let mut normalized = text.replace("\r\n", "\n").replace('\r', "\n");
        if !normalized.ends_with('\n') {
            normalized.push('\n');
        }

        if let Some(handle) = self.active_window().terminal_manager.get(terminal_id) {
            handle.write(normalized.as_bytes());
            self.focus_terminal_buffer(terminal_id);
            // After `enter_terminal_mode`'s generic message — the send
            // destination is the more useful thing to surface.
            self.set_status_message(t!("terminal.sent_selection", id = terminal_id.0).to_string());
        }
    }

    /// Restart the exited terminal process in the active buffer, rejoining the
    /// agent conversation when the terminal carries an agent-resume spec.
    ///
    /// This is the per-buffer form of what reactivating a workspace does for a
    /// whole window — same argv precedence, same authority wrapper, same
    /// scrollback file — so a Claude (or codex/aider/…) session whose process
    /// quit can be picked back up without reopening the session. Reachable from
    /// the command palette, the Terminal menu, and the status-bar indicator.
    ///
    /// No-ops with an explanatory status message when the active buffer isn't a
    /// terminal, or is a terminal that is still running (restarting a live
    /// agent would kill it).
    pub fn restart_terminal(&mut self) {
        let buffer_id = self.active_buffer();
        if self.active_window().exited_terminal(buffer_id).is_none() {
            let message = if self.active_window().is_terminal_buffer(buffer_id) {
                t!("terminal.restart_still_running")
            } else {
                t!("terminal.restart_unavailable")
            };
            self.set_status_message(message.to_string());
            return;
        }
        // Says why on the status bar; the generic failure below would hide it.
        if self.active_window_mut().refuse_terminal_spawn_if_blocked() {
            return;
        }

        let Some(terminal_id) = self.active_window_mut().restart_terminal_buffer(buffer_id) else {
            self.set_status_message(t!("terminal.restart_failed").to_string());
            return;
        };

        // Come back live at the prompt, exactly like diving into a restored
        // session does — the point of a restart is to keep working, not to
        // land in scrollback of the transcript.
        self.focus_terminal_buffer(terminal_id);
        self.relayout();
        self.set_status_message(t!("terminal.restarted", id = terminal_id.0).to_string());
    }

    /// Focus the buffer of the given terminal: jump to the split that
    /// shows it, or — when it sits in a background tab — focus its host
    /// split and bring the tab forward; then enable terminal mode so
    /// keystrokes go to the prompt.
    fn focus_terminal_buffer(&mut self, terminal_id: TerminalId) {
        let Some(buffer_id) = self
            .active_window()
            .terminal_buffers
            .iter()
            .find_map(|(buffer, tb)| (tb.terminal_id == terminal_id).then_some(*buffer))
        else {
            return;
        };

        // Prefer a split currently showing the terminal; otherwise the
        // split holding it as a background tab. `focus_split` handles
        // both (it delegates to the tab-switch path when the target is
        // the active split).
        let target_split = self.active_window().buffers.splits().and_then(|(mgr, vs)| {
            mgr.splits_for_buffer(buffer_id)
                .into_iter()
                .find(|leaf| {
                    vs.get(leaf)
                        .is_some_and(|v| v.shown_buffer() == Some(buffer_id))
                })
                .or_else(|| {
                    vs.iter()
                        .find(|(_, view_state)| view_state.has_buffer(buffer_id))
                        .map(|(split_id, _)| *split_id)
                })
        });
        if let Some(split_id) = target_split {
            self.focus_split(split_id, buffer_id);
        } else {
            self.switch_buffer(buffer_id);
        }

        // `focus_split` enables terminal mode for the cross-split case,
        // but a tab switch resumes it only when the terminal was left in
        // terminal mode. Enter it explicitly — this also re-enables
        // editing and scrolls a previously-synced scrollback view back
        // to the live prompt.
        self.enter_terminal_mode();
    }

    /// Text that "send to terminal" operates on, mirroring
    /// `copy_selection`'s precedence: block selection first, then
    /// regular selections (joined by newline), else each cursor's
    /// current line (without its line ending).
    fn selection_or_cursor_line_text(&mut self) -> String {
        if self
            .active_cursors()
            .iter()
            .any(|(_, cursor)| cursor.has_block_selection())
        {
            return self.copy_block_selection_text();
        }

        let ranges: Vec<_> = self
            .active_cursors()
            .iter()
            .filter_map(|(_, cursor)| cursor.selection_range())
            .collect();
        if !ranges.is_empty() {
            let state = self.active_state_mut();
            let mut text = String::new();
            for range in ranges {
                if !text.is_empty() {
                    text.push('\n');
                }
                text.push_str(&state.get_text_range(range.start, range.end));
            }
            return text;
        }

        let estimated_line_length = 80;
        let positions: Vec<_> = self
            .active_cursors()
            .iter()
            .map(|(_, cursor)| cursor.position)
            .collect();
        let state = self.active_state_mut();
        let mut text = String::new();
        for pos in positions {
            let mut iter = state.buffer.line_iterator(pos, estimated_line_length);
            if let Some((_start, content)) = iter.next_line() {
                if !text.is_empty() {
                    text.push('\n');
                }
                text.push_str(content.trim_end_matches(['\n', '\r']));
            }
        }
        text
    }

    // `is_terminal_buffer` and `get_terminal_id` moved to `impl Window`
    // (in `window.rs`). Editor callers reach them via
    // `self.active_window().is_terminal_buffer(...)` /
    // `.get_terminal_id(...)`.

    // `get_active_terminal_state`, `send_terminal_input`,
    // `send_terminal_key`, `send_terminal_mouse`, and
    // `is_terminal_in_alternate_screen` live on `impl Window` — they
    // only touch this window's `terminal_buffers` + `terminal_manager`.
    // Call them via `self.active_window()` / `self.active_window_mut()`.

    /// Handle terminal input when in terminal mode
    pub fn handle_terminal_key(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        // Check for escape sequences to exit terminal mode
        // Ctrl+Space, Ctrl+], or Ctrl+` to exit (Ctrl+\ sends SIGQUIT on Unix)
        if modifiers.contains(crossterm::event::KeyModifiers::CONTROL) {
            match code {
                crossterm::event::KeyCode::Char(' ')
                | crossterm::event::KeyCode::Char(']')
                | crossterm::event::KeyCode::Char('`') => {
                    // The user dropped the focused split into read-only
                    // scrollback (recorded per-split so re-focusing keeps it).
                    self.enter_terminal_scrollback();
                    self.set_status_message(
                        "Terminal mode disabled - read only (Ctrl+Space to resume)".to_string(),
                    );
                    return true;
                }
                _ => {}
            }
        }

        // Send the key to the terminal
        self.active_window_mut().send_terminal_key(code, modifiers);
        true
    }

    /// Re-enter terminal mode from read-only buffer view
    ///
    /// This truncates the backing file to remove the visible screen tail
    /// that was appended when we exited terminal mode, leaving only the
    /// incrementally-streamed scrollback history.
    pub fn enter_terminal_mode(&mut self) {
        if self
            .active_window()
            .is_terminal_buffer(self.active_buffer())
        {
            // Resuming into live mode: clear the focused split's scrollback
            // edge (so this split streams the live grid again) and focus the
            // terminal pane. Other splits keep their own per-split mode.
            let __active = self.active_buffer();
            let __leaf = self.active_window().effective_active_split();
            self.active_window_mut()
                .set_split_terminal_scrollback(__leaf, __active, false);
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Terminal;

            // Re-enable editing when in terminal mode (input goes to PTY)
            let __buffer_id = self.active_buffer();
            if let Some(state) = self
                .windows
                .get_mut(&self.active_window)
                .map(|w| &mut w.buffers)
                .expect("active window present")
                .get_mut(&__buffer_id)
            {
                state.editing_disabled = false;
                state.margins.configure_for_line_numbers(false);
            }
            let __active_split = self.active_window().effective_active_split();
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&__active_split)
            {
                // Keep the grid-wrap config (fresh#2649) — the live grid
                // overlays the buffer view, but scroll math still reads
                // these flags until the next scroll-back visit re-syncs.
                view_state.buffer_tab_state_mut().viewport.line_wrap_enabled = true;
                view_state.buffer_tab_state_mut().viewport.grid_wrap = true;
                // A selection made in the scrollback view must not outlive
                // the visit: the anchor would otherwise re-materialize as a
                // phantom selection on the next scrollback entry (the sync
                // pins only the cursor *position*) and re-suppress the
                // output-driven auto-resume in `handle_terminal_output`.
                view_state
                    .buffer_tab_state_mut()
                    .cursors
                    .map(|c| c.clear_selection());
            }

            // Truncate backing file to remove visible screen tail and scroll to bottom
            if let Some(terminal_id) = self.active_window().get_terminal_id(self.active_buffer()) {
                // Another split may still be reading the tail in scroll-back
                self.active_window_mut().pin_terminal_view_tail(terminal_id);
                // Truncate backing file to remove visible screen that was appended
                if let Some(backing_path) = self
                    .active_window()
                    .terminal_backing_files
                    .get(&terminal_id)
                {
                    if let Some(handle) = self.active_window().terminal_manager.get(terminal_id) {
                        if let Ok(mut state) = handle.state.lock() {
                            // Cut the visible-screen tail back out,
                            // keeping scrollback the read loop streamed in
                            // after it meanwhile (fresh#3151, #3645).
                            let fs = terminal_backing_fs();
                            let mut file = crate::services::terminal::BackingFileAt {
                                fs: fs.as_ref(),
                                path: backing_path,
                            };
                            if let Err(e) = state.cut_backing_file_tail(&mut file) {
                                tracing::warn!("Failed to truncate terminal backing file: {}", e);
                            }
                        }
                    }
                }

                // Scroll terminal to bottom when re-entering
                if let Some(handle) = self.active_window().terminal_manager.get(terminal_id) {
                    if let Ok(mut state) = handle.state.lock() {
                        state.scroll_to_bottom();
                    }
                }
            }

            // Ensure terminal PTY is sized correctly for current split dimensions
            self.resize_visible_terminals();

            self.set_status_message(t!("status.terminal_mode_enabled").to_string());
        }
    }

    /// Drop the focused split into read-only scrollback for its terminal —
    /// the inverse of [`Editor::enter_terminal_mode`]. Records the edge
    /// per-split (so other splits on the same terminal keep their own state)
    /// and lets the single derivation project the key context and refresh the
    /// read-only buffer view. No-op if the active buffer isn't a terminal.
    pub fn enter_terminal_scrollback(&mut self) {
        if self
            .active_window()
            .is_terminal_buffer(self.active_buffer())
        {
            let buf = self.active_buffer();
            let leaf = self.active_window().effective_active_split();
            self.active_window_mut()
                .set_split_terminal_scrollback(leaf, buf, true);
            self.active_window_mut().sync_terminal_mode_flags();
        }
    }

    /// A wheel-down that leaves the focused terminal's scrollback view at its
    /// end resumes following the live grid: the bottom of the snapshot is
    /// where the grid was when the view was taken, and the grid has moved on
    /// since — this is how a terminal emulator's scrolled-up view returns to
    /// the live output.
    ///
    /// Only for the focused split, and only while the editor pane owns the
    /// keyboard — [`Editor::enter_terminal_mode`] acts on the focused split
    /// and takes the keyboard, so resuming while the file explorer or a
    /// prompt has focus would steal it. Never for a terminal whose process
    /// has exited (there is no live grid to return to), nor while a
    /// selection is pending (resuming would discard it).
    pub(crate) fn resume_terminal_at_scrollback_end(&mut self, pane: LeafId, buffer_id: BufferId) {
        let resume = self.focused_terminal_scrollback_at_end(buffer_id)
            && self.active_window().effective_active_split() == pane;
        if resume {
            self.enter_terminal_mode();
        }
    }

    /// Whether the focused split is reading terminal `buffer_id`'s scrollback
    /// with its view at the end — not scrolled up into history — while the
    /// editor pane owns the keyboard and nothing pins the view (a pending
    /// selection, an exited process). Such a view is following the terminal
    /// as far as the user is concerned, so returning it to the live grid
    /// loses nothing; a view scrolled up is one the user is reading.
    pub(crate) fn focused_terminal_scrollback_at_end(&mut self, buffer_id: BufferId) -> bool {
        let win = self.active_window();
        let leaf = win.effective_active_split();
        if win.key_context != crate::input::keybindings::KeyContext::Normal
            || win.active_buffer() != buffer_id
            || !win.split_terminal_scrollback(leaf, buffer_id)
            || win.exited_terminals.contains_key(&buffer_id)
            || self.terminal_selection_pins_view()
        {
            return false;
        }
        let win = self.active_window_mut();
        win.split_view_on_live_frame(buffer_id, leaf) || win.split_view_at_end(buffer_id, leaf)
    }

    /// Whether a text selection in the focused pane pins its terminal view:
    /// a drag that just started on the live grid
    /// (`PointerDrag::TerminalPress`), an in-progress selection drag, or a
    /// completed selection waiting to be copied. Resuming the live grid
    /// would destroy it — the exact case drag-to-select exists for.
    pub(crate) fn terminal_selection_pins_view(&self) -> bool {
        let win = self.active_window();
        matches!(
            win.mouse_state.drag,
            Some(
                crate::app::types::PointerDrag::Selection(_)
                    | crate::app::types::PointerDrag::TerminalPress { .. }
            )
        ) || (win.buffers.splits().is_some() && {
            let c = win.focused_view().cursors.primary();
            c.anchor.is_some_and(|a| a != c.position)
        })
    }

    /// Get terminal content for rendering
    pub fn get_terminal_content(
        &self,
        buffer_id: BufferId,
    ) -> Option<Vec<Vec<crate::services::terminal::TerminalCell>>> {
        let terminal_id = self.active_window().get_terminal_id(buffer_id)?;
        let handle = self.active_window().terminal_manager.get(terminal_id)?;
        let state = handle.state.lock().ok()?;

        let (_, rows) = state.size();
        let mut content = Vec::with_capacity(rows as usize);

        for row in 0..rows {
            content.push(state.get_line(row));
        }

        Some(content)
    }
}

impl Window {
    /// The visible screen of each of this window's terminals, read from
    /// memory, for the plugin API's `getTerminalScreens`.
    pub(crate) fn terminal_screens(&self) -> Vec<fresh_core::api::TerminalScreen> {
        self.terminal_buffers
            .iter()
            .filter_map(|(buffer_id, info)| {
                let handle = self.terminal_manager.get(info.terminal_id)?;
                let state = handle.state.lock().ok()?;
                Some(fresh_core::api::TerminalScreen {
                    buffer_id: buffer_id.0 as u64,
                    lines: state.screen_lines(),
                    styled: state.screen_styled_lines(),
                    palette: state.pane_colors().ansi.map(|c| c.rgb()),
                    file: self
                        .terminal_backing_files
                        .get(&info.terminal_id)
                        .map(|p| p.to_string_lossy().into_owned())
                        .unwrap_or_default(),
                    name: self
                        .buffer_metadata
                        .get(buffer_id)
                        .map(|m| m.display_name.clone())
                        .unwrap_or_default(),
                })
            })
            .collect()
    }

    /// Get the terminal state for the active buffer (if it's a terminal buffer).
    pub fn get_active_terminal_state(
        &self,
    ) -> Option<std::sync::MutexGuard<'_, crate::services::terminal::TerminalState>> {
        let terminal_id = self.get_terminal_id(self.active_buffer())?;
        let handle = self.terminal_manager.get(terminal_id)?;
        handle.state.lock().ok()
    }

    /// Send input bytes to this window's active terminal (no-op if the
    /// active buffer is not a terminal).
    pub fn send_terminal_input(&mut self, data: &[u8]) {
        if let Some(terminal_id) = self.get_terminal_id(self.active_buffer()) {
            if let Some(handle) = self.terminal_manager.get(terminal_id) {
                handle.write(data);
            }
        }
    }

    /// Send `text` to this window's active terminal as a **paste**, rather
    /// than as the keystrokes the same bytes would be.
    ///
    /// Which of those the child sees is its own decision, announced by
    /// DECSET 2004: a line editor (readline in bash/zsh/fish, an agent CLI's
    /// input box) turns bracketed paste on precisely so it can tell one from
    /// the other, and then reads a bare `\n` as the Enter key. Handing such a
    /// child the raw clipboard bytes therefore submits every line but the
    /// last — the paste "only pastes the tail", because everything before it
    /// already ran. Wrapping the text in `ESC [ 200 ~` … `ESC [ 201 ~` is what
    /// makes it arrive as one inert block.
    ///
    /// `ESC` is stripped from the wrapped payload: it is what a premature
    /// `ESC [ 201 ~` inside the clipboard would need to break out of the
    /// brackets and have the rest of the text executed, and pasted text has
    /// no business carrying control sequences either way.
    ///
    /// With the mode off the child cannot distinguish paste from typing at
    /// all, so the honest thing is to send what the keyboard would: line
    /// breaks become `\r`, the byte the Enter key produces.
    pub fn send_terminal_paste(&mut self, text: &str) {
        let bracketed = self
            .get_active_terminal_state()
            .is_some_and(|state| state.is_bracketed_paste());
        let payload = if bracketed {
            let mut out = String::with_capacity(text.len() + PASTE_START.len() + PASTE_END.len());
            out.push_str(PASTE_START);
            out.extend(text.chars().filter(|c| *c != '\x1b'));
            out.push_str(PASTE_END);
            out
        } else {
            text.replace("\r\n", "\r").replace('\n', "\r")
        };
        self.send_terminal_input(payload.as_bytes());
    }

    /// Send a key event to this window's active terminal. Picks
    /// "application cursor" vs "normal cursor" escape sequences, and
    /// the kitty keyboard protocol encoding when the child enabled it,
    /// based on the terminal's current state.
    pub fn send_terminal_key(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) {
        use crate::services::terminal::pty::{key_to_pty_bytes, kitty_encoded_key, KittyKeyFlags};
        let (app_cursor, kitty) = self
            .get_active_terminal_state()
            .map(|s| (s.is_app_cursor(), s.kitty_key_flags()))
            .unwrap_or((false, KittyKeyFlags::empty()));
        let bytes = kitty_encoded_key(code, modifiers, kitty)
            .or_else(|| key_to_pty_bytes(code, modifiers, app_cursor));
        if let Some(bytes) = bytes {
            self.send_terminal_input(&bytes);
        }
    }

    /// Send a mouse event to this window's active terminal.
    pub fn send_terminal_mouse(
        &mut self,
        col: u16,
        row: u16,
        kind: crate::input::handler::TerminalMouseEventKind,
        modifiers: crossterm::event::KeyModifiers,
    ) {
        use crate::input::handler::TerminalMouseEventKind;

        // Check if terminal uses SGR mouse encoding.
        let use_sgr = self
            .get_active_terminal_state()
            .map(|s| s.uses_sgr_mouse())
            .unwrap_or(true);

        // Alternate-scroll mode converts the wheel into arrow keys so the
        // wheel scrolls pagers like `less`/`man` that don't track the mouse.
        // It must be suppressed whenever the program is itself tracking the
        // mouse: such a program (e.g. Claude Code in its full-screen
        // "no-flicker" mode) requested mouse reporting precisely so it can
        // scroll its own viewport from wheel events. Forwarding synthesized
        // Up/Down arrows instead leaks them into the program's input — for
        // Claude Code that cycles prompt/message history rather than
        // scrolling. This mirrors xterm/alacritty, where alternate scroll is
        // inactive while any mouse-tracking mode is on.
        //
        // Note `ALTERNATE_SCROLL` is on by default in alacritty_terminal, so
        // this branch would otherwise fire for every wheel event forwarded to
        // an alternate-screen program — the `wants_mouse` guard is what keeps
        // mouse-aware programs receiving real wheel reports.
        let wants_mouse = self
            .get_active_terminal_state()
            .map(|s| s.wants_mouse_events())
            .unwrap_or(false);
        let uses_alt_scroll = !wants_mouse
            && self
                .get_active_terminal_state()
                .map(|s| s.uses_alternate_scroll())
                .unwrap_or(false);

        if uses_alt_scroll {
            match kind {
                TerminalMouseEventKind::ScrollUp => {
                    for _ in 0..3 {
                        self.send_terminal_input(b"\x1b[A");
                    }
                    return;
                }
                TerminalMouseEventKind::ScrollDown => {
                    for _ in 0..3 {
                        self.send_terminal_input(b"\x1b[B");
                    }
                    return;
                }
                // Alternate scroll is vertical-only, in xterm as here: there is
                // no horizontal counterpart to synthesize (Left/Right arrows
                // would walk the shell's cursor through the command line, not
                // pan anything). Reaching this arm also means the program never
                // enabled mouse reporting — `uses_alt_scroll` requires
                // `!wants_mouse` — so falling through to a real mouse report
                // would inject bytes it never asked for. Drop it instead.
                TerminalMouseEventKind::ScrollLeft | TerminalMouseEventKind::ScrollRight => {
                    return;
                }
                _ => {}
            }
        }

        let bytes = if use_sgr {
            encode_sgr_mouse(col, row, kind, modifiers)
        } else {
            encode_x10_mouse(col, row, kind, modifiers)
        };

        if let Some(bytes) = bytes {
            self.send_terminal_input(&bytes);
        }
    }

    /// Check if the given terminal buffer in this window is in
    /// alternate-screen mode (vim/less/htop etc.).
    pub fn is_terminal_in_alternate_screen(&self, buffer_id: BufferId) -> bool {
        if let Some(terminal_id) = self.get_terminal_id(buffer_id) {
            if let Some(handle) = self.terminal_manager.get(terminal_id) {
                if let Ok(state) = handle.state.lock() {
                    return state.is_alternate_screen();
                }
            }
        }
        false
    }

    /// Resize a single terminal buffer's PTY (only if `buffer_id`
    /// belongs to this window's terminal_buffers map).
    pub fn resize_terminal(&mut self, buffer_id: BufferId, cols: u16, rows: u16) {
        if let Some(terminal_id) = self.get_terminal_id(buffer_id) {
            if let Some(handle) = self.terminal_manager.get_mut(terminal_id) {
                handle.resize(cols, rows);
            }
        }
    }

    /// The rect the editor splits lay out into, mirroring the renderer
    /// (`render.rs::compute_dock_split` + the file-explorer split): the
    /// editor-global dock claims the leftmost `dock_cols`, then the file
    /// explorer claims a slice of the remaining chrome, and the splits get
    /// what's left. `dock_cols` is pushed down by `Editor::relayout`.
    /// Computing the file-explorer width against the post-dock chrome
    /// width (not the full screen) matches the renderer exactly, so split
    /// geometry derived from this lines up with the cells actually drawn.
    ///
    /// The vertical bands come from the same toggles the renderer lays out
    /// against — through [`frame::fixed_rows`], which is *the* copy of that
    /// sum. Adding them up here instead is a mistake this function has now
    /// made twice: hard-coding "menu bar + status bar" over-reported the
    /// height by a row whenever the prompt line was shown, so a panel that
    /// sizes itself to the pane it is told it has (the code tour's dock panel)
    /// emitted one row too many and its hint bar fell off the bottom of the
    /// dock; and the fix for that missed the **search-options row**, which is
    /// one cell tall whenever a search prompt is up, so every pane was a row
    /// too tall again with the search bar showing.
    ///
    /// It cannot be a read of the frame's body rectangle (`Editor::body_area`):
    /// `apply_layout` calls this *after* setting a new size and *before* the
    /// frame that would record it, and getting the previous frame's answer
    /// there is the bug this whole migration is about. So it stays a function
    /// of state — of the same state, through the same rule. The field's name
    /// says which of the two it is.
    pub(crate) fn editor_content_area(&self) -> ratatui::layout::Rect {
        let vertical_rows = crate::view::shell::frame::fixed_rows(
            self.menu_bar_visible,
            self.status_bar_visible,
            self.prompt
                .as_ref()
                .is_some_and(|p| p.prompt_type.has_search_options()),
            self.prompt_line_visible,
        );
        let menu_rows = u16::from(self.menu_bar_visible);
        let chrome_width = self.terminal_width.saturating_sub(self.dock_cols);
        let file_explorer_width = if self.file_explorer_visible {
            self.file_explorer_width.to_cols(chrome_width)
        } else {
            0
        };
        let editor_x = match self.file_explorer_side {
            crate::config::FileExplorerSide::Left => {
                self.dock_cols.saturating_add(file_explorer_width)
            }
            crate::config::FileExplorerSide::Right => self.dock_cols,
        };
        let editor_width = chrome_width.saturating_sub(file_explorer_width);
        ratatui::layout::Rect::new(
            editor_x,
            menu_rows,
            editor_width,
            self.terminal_height.saturating_sub(vertical_rows),
        )
    }

    /// End the synchronized updates of this window's terminals that timed
    /// out. Whether any did (their screens changed).
    pub(crate) fn expire_terminal_syncs(&self) -> bool {
        let mut expired = false;
        for id in self.terminal_manager.terminal_ids() {
            if let Some(handle) = self.terminal_manager.get(id) {
                if let Ok(mut state) = handle.state.lock() {
                    expired |= state.expire_sync();
                }
            }
        }
        expired
    }

    /// Whether `leaf`'s scroll-back view of terminal `buffer_id` starts at or
    /// past the frame the live grid showed when the view was taken — the
    /// snapshot's last screen, which is its end as far as reading goes. The
    /// snapshot ends with a newline, so a grid as tall as the pane leaves one
    /// empty line to scroll to below it; that does not make the view
    /// "scrolled up".
    pub(crate) fn split_view_on_live_frame(&mut self, buffer_id: BufferId, leaf: LeafId) -> bool {
        let Some(terminal_id) = self.get_terminal_id(buffer_id) else {
            return false;
        };
        let Some(frame_start) = self
            .terminal_manager
            .get(terminal_id)
            .and_then(|handle| handle.state.lock().ok())
            .map(|state| state.backing_file_history_end() as usize)
        else {
            return false;
        };
        self.buffers
            .with_buffer_and_split(buffer_id, leaf, |state, view| {
                view.viewport.top_byte() >= frame_start.min(state.buffer.len())
            })
            .unwrap_or(false)
    }

    /// Size each terminal on screen to the grid the layout just gave its
    /// pane (its content slot and scrollbar column — the cells the live grid
    /// is painted into), when that grid is new. Run by every frame after it
    /// lays the panes out: a pane's chrome can change without a resize event
    /// (a tab bar toggled, a buffer becoming a terminal), and the program
    /// must be told the size it is shown at.
    ///
    /// Only when the frame's own grid for that pane and terminal changed
    /// since the frame last sized it (`frame_fitted_terminals`), as a resize
    /// event would: a terminal follows the view last used, and another view
    /// of it (a web client's, at its own size) must not be overruled every
    /// frame by this one. The record is what this frame asked for, compared
    /// only with what it asks for next, so it cannot disagree with anything.
    pub(crate) fn fit_terminals_to_panes(&mut self) {
        // One size per terminal: one shown in two panes of different sizes
        // takes the last one's, as `resize_visible_terminals` does, rather
        // than being resized back and forth every frame.
        let mut fits: Vec<(crate::model::event::LeafId, BufferId, (u16, u16))> = Vec::new();
        for (leaf, buffer, _) in self.visible_panes() {
            if !self.terminal_buffers.contains_key(&buffer) {
                continue;
            }
            let Some(grid) = self.pane_rects.grid(leaf) else {
                continue;
            };
            if grid.width == 0 || grid.height == 0 {
                continue;
            }
            fits.retain(|(_, b, _)| *b != buffer);
            fits.push((leaf, buffer, (grid.width, grid.height)));
        }
        // What the frame no longer shows, it no longer remembers: a pane that
        // shows the terminal again is sized again.
        self.frame_fitted_terminals
            .retain(|(leaf, buffer), _| fits.iter().any(|(l, b, _)| l == leaf && b == buffer));
        for (leaf, buffer, size) in fits {
            if self.frame_fitted_terminals.insert((leaf, buffer), size) != Some(size) {
                self.resize_terminal(buffer, size.0, size.1);
            }
        }
    }

    /// Resize all this window's visible terminal PTYs to match their
    /// current split dimensions, and re-pin the scroll-back view's grid
    /// wrap column to the same pane width. Reads the panes as the last
    /// layout placed them ([`Self::visible_panes`]); an editor-side caller
    /// that has just changed the grid goes through
    /// `Editor::resize_visible_terminals`, which lays it out first.
    pub fn resize_visible_terminals(&mut self) {
        if self.buffers.splits().is_none() {
            return;
        }
        let visible_buffers = self.visible_panes();

        // (split, terminal buffer, grid cols, grid rows). Collected first
        // because applying it needs `&mut self` for both the terminal manager
        // and the split view states.
        let mut plan: Vec<(crate::model::event::LeafId, BufferId, u16, u16)> = Vec::new();
        for (split_id, buffer_id, _pane) in visible_buffers {
            if self.terminal_buffers.contains_key(&buffer_id) {
                let (cols, rows) = self.terminal_grid_in(split_id).unwrap_or((0, 0));
                plan.push((split_id, buffer_id, cols, rows));
            }
        }

        for (split_id, buffer_id, grid_cols, grid_rows) in plan {
            if grid_cols > 0 && grid_rows > 0 {
                self.resize_terminal(buffer_id, grid_cols, grid_rows);
            }

            // Re-pin the grid wrap column of this split's scroll-back view.
            // `sync_terminal_to_buffer` pins the capture-time width on entry,
            // but nothing revisited it when the *pane* later changed width
            // (a sibling split created or closed, a maximize toggled, a
            // dock/explorer drag). The captured backing file holds unwrapped
            // logical lines, so a stale, wider column simply clipped every
            // line at the pane edge and lost the rest (fresh#2649 follow-up).
            // Pushing it here keeps it on the same one-directional funnel as
            // the PTY size, for every split showing the terminal.
            if grid_cols > 0 {
                if let Some(vs) = self
                    .buffers
                    .split_view_states_mut()
                    .and_then(|vs_map| vs_map.get_mut(&split_id))
                {
                    if let Some(buf_state) = vs.buffer_state_mut(buffer_id) {
                        buf_state.viewport.wrap_column = Some(grid_cols as usize);
                    }
                }
            }
        }
    }

    /// Before terminal `terminal_id`'s backing file is rewritten past its
    /// history end (its screen tail cut out or written anew), load those
    /// bytes of the terminal's scroll-back view into memory: a view of a
    /// large file reads it lazily, and would otherwise show what the rewrite
    /// put there — in every split showing it. The history before that point
    /// is never rewritten, so it can stay on disk.
    pub(crate) fn pin_terminal_view_tail(
        &mut self,
        terminal_id: crate::services::terminal::TerminalId,
    ) {
        let Some(history_end) = self.terminal_manager.get(terminal_id).and_then(|handle| {
            handle
                .state
                .lock()
                .ok()
                .map(|s| s.backing_file_history_end())
        }) else {
            return;
        };
        let viewing: Vec<BufferId> = self
            .terminal_buffers
            .iter()
            .filter(|(_, tb)| tb.terminal_id == terminal_id)
            .map(|(&buffer_id, _)| buffer_id)
            .collect();
        for buffer_id in viewing {
            if let Some(state) = self.buffers.get_mut(&buffer_id) {
                let len = state.buffer.len();
                let from = (history_end as usize).min(len);
                if state.buffer.is_large_file() && from < len {
                    if let Err(e) = state.buffer.get_text_range_mut(from, len - from) {
                        tracing::warn!("Failed to load terminal scroll-back tail: {}", e);
                    }
                }
            }
        }
    }

    /// Sync terminal content to the active terminal buffer's text view
    /// for read-only viewing / selection.
    ///
    /// Incremental streaming architecture:
    /// 1. Scrollback has already been streamed to the backing file during PTY reads.
    /// 2. We append the visible screen (~50 lines) to the backing file.
    /// 3. Reload the buffer from the backing file (lazy load for large files).
    ///
    /// Performance: O(screen_size) instead of O(total_history).
    pub fn sync_terminal_to_buffer(&mut self, buffer_id: BufferId) {
        let Some(terminal_id) = self.get_terminal_id(buffer_id) else {
            return;
        };
        // Get the backing file path
        let backing_file = match self.terminal_backing_files.get(&terminal_id) {
            Some(path) => path.clone(),
            None => return,
        };

        // Append visible screen to backing file
        // The scrollback has already been incrementally streamed by the PTY read loop.
        // Capture the file size *just before* the append so the viewport
        // can anchor to it below — that byte offset is the first byte of
        // the visible screen we're about to append, which is exactly
        // where the live PTY grid drew its row 0.
        let mut history_end_byte: Option<u64> = None;
        // In-history head of a still-in-progress line taller than the pane
        // that `append_visible_screen` re-attaches to the first appended
        // logical line (fresh#2649): the viewport starts `rows` visual rows
        // into that line so the exit frame is exactly the live grid.
        let mut prepended = crate::services::terminal::PrependedHead::default();
        // Grid width at capture time — the scroll-back view wraps at this
        // exact column count so it lays out identically to the live grid.
        let mut grid_cols: Option<usize> = None;
        if let Some(handle) = self.terminal_manager.get(terminal_id) {
            if let Ok(mut state) = handle.state.lock() {
                let (cols, _) = state.size();
                grid_cols = Some(cols as usize);

                // Cuts out the tail an earlier visit or checkpoint left, flushes
                // scrollback not in the file yet (in particular lines a resize
                // spilled from the screen into history, on a terminal with no
                // output since), and appends the visible screen.
                let fs = terminal_backing_fs();
                let mut file = crate::services::terminal::BackingFileAt {
                    fs: fs.as_ref(),
                    path: &backing_file,
                };
                match state.write_backing_file_tail(&mut file) {
                    Ok(head) => {
                        prepended = head;
                        // The buffer is reloaded with this tail just below.
                        state.scrollback_view_loaded();
                    }
                    Err(e) => {
                        tracing::error!("Failed to append visible screen to backing file: {}", e)
                    }
                }
                history_end_byte = Some(state.backing_file_history_end());
            }
        }

        // Reload buffer from the backing file (reusing existing file loading).
        // Force text mode: raw PTY scrollback can contain control bytes that
        // would otherwise trip binary detection, dropping ANSI colors and
        // showing escape-code fragments in scrollback mode (#2449).
        let large_file_threshold = self.resources.config.editor.large_file_threshold_bytes as usize;
        if let Ok(new_state) = EditorState::from_file_with_languages_force_text(
            &backing_file,
            self.terminal_width,
            self.terminal_height,
            large_file_threshold,
            &self.resources.grammar_registry,
            &self.resources.config.languages,
            terminal_backing_fs(),
        ) {
            let total_bytes = new_state.buffer.total_bytes();
            if let Some(state) = self.buffers.get_mut(&buffer_id) {
                *state = new_state;
                // Terminal buffers should never be considered "modified"
                state.buffer.set_modified(false);
            }
            // Anchor the viewport at the first byte of the appended
            // visible screen and place the cursor there too. The scroll-
            // back view now opens with the just-appended PTY rows at the
            // top — exactly where the live grid drew them — so exit is
            // pixel-identical to the last terminal-mode tick even when
            // most of the screen is blank (post-`clear` / `reset`). The
            // old `cursor = total_bytes` + `ensure_cursor_visible` path
            // anchored the bottom row instead, which pulled older
            // scrollback into rows the PTY had drawn blank.
            let anchor_byte = history_end_byte
                .map(|h| (h as usize).min(total_bytes))
                .unwrap_or(total_bytes);
            // `effective_active_split` needs a split layout; the guard
            // below is the one this path always had.
            let focused = self
                .buffers
                .splits()
                .is_some()
                .then(|| self.effective_active_split());
            if let (Some(focused), Some((_, view_states))) = (focused, self.buffers.splits_mut()) {
                // The terminal's own view state in the pane the user is in —
                // not whatever buffer that pane has as its tab.
                if let Some(view_state) = view_states
                    .get_mut(&focused)
                    .and_then(|vs| vs.buffer_state_mut(buffer_id))
                {
                    // The anchor line may carry a re-attached in-history
                    // head (a tall in-progress line, fresh#2649): the grid
                    // view starts `prepended.rows` visual rows into it so
                    // row 0 on screen is the live grid's row 0, with the
                    // head reachable by scrolling up. The cursor lands on
                    // the first visible cell (`prepended.bytes` past the
                    // line start), not on the line start hidden above.
                    let cursor_byte = anchor_byte.saturating_add(prepended.bytes).min(total_bytes);
                    view_state.cursors.primary_mut().position = cursor_byte;
                    view_state.viewport.set_top_byte(anchor_byte);
                    view_state.viewport.set_top_view_line_offset(prepended.rows);
                    view_state.viewport.left_column = 0;
                }
            }
        }

        // Mark buffer as editing-disabled while in non-terminal mode
        if let Some(state) = self.buffers.get_mut(&buffer_id) {
            state.editing_disabled = true;
            state.margins.configure_for_line_numbers(false);
        }

        // Refresh line-wrap state for the scroll-back view and arm the
        // skip_ensure_visible flag so the next render does *not* run
        // `Viewport::ensure_visible` against the cursor we just pinned.
        // Without this the renderer would notice that the cursor sits
        // on the viewport's top row, treat that as "above the scroll
        // margin", and scroll `top_byte` up by `scroll_offset` lines —
        // pulling pre-existing scrollback above the appended visible
        // screen and undoing the anchor. The flag is consumed
        // (cleared) by the first navigation / scroll action, so normal
        // scrolling still works after that.
        //
        // Also force the per-buffer gutter / current-line-highlight off
        // here as the exit-path's last line of defense. Spawn /
        // workspace-restore code paths each have their own setup, and a
        // single missed spot leaks a gutter pop-in on exit — pinning
        // them on this path covers any terminal regardless of how its
        // view state was created.
        // The pane the user is in (a shown group's focused panel included),
        // resolved before the view states are borrowed.
        let focused = self
            .buffers
            .splits()
            .is_some()
            .then(|| self.effective_active_split());
        if let (Some(focused), Some((_, view_states))) = (focused, self.buffers.splits_mut()) {
            // The focused split's view state may not yet have a keyed
            // entry for the terminal buffer (e.g. user just pressed
            // Alt+] into a split that has the terminal as a tab but
            // never displayed it before). ensure_buffer_state will
            // create one with defaults (show_line_numbers=true) the
            // very first time — so we have to *immediately* override
            // those defaults here, otherwise the next render flashes
            // a gutter for restored terminals.
            //
            // Also force the gutter / current-line-highlight off on
            // every other split that has this terminal as a tab. A
            // single missed BufferViewState (e.g. created lazily by
            // workspace restore + Alt+]) leaks a gutter pop-in.
            for vs in view_states.values_mut() {
                if vs.has_buffer(buffer_id) {
                    let buf_state = vs.ensure_buffer_state(buffer_id);
                    buf_state.show_line_numbers = false;
                    buf_state.highlight_current_line = false;
                    // Terminal scroll-back soft-wraps in *grid* mode
                    // (fresh#2649): exact-column rows at the capture-time
                    // PTY width, so the view lays out identically to the
                    // live grid and entering scroll-back never reflows.
                    // The renderer and the mouse-wheel / scrollbar scroll
                    // math both branch on these flags and share the grid
                    // row model, so scrolling up then back down stays
                    // stable (symptom 2). Grid row counting is
                    // allocation-free and viewport-local, and the
                    // whole-buffer visual-row index keeps its size gates,
                    // so the fresh#2608/#2610 freeze doesn't return.
                    buf_state.viewport.line_wrap_enabled = true;
                    buf_state.viewport.grid_wrap = true;
                    buf_state.viewport.wrap_indent = false;
                    if let Some(cols) = grid_cols {
                        buf_state.viewport.wrap_column = Some(cols);
                    }
                }
            }
            // The terminal's own view state in that pane — the one the
            // anchor was pinned on — not whatever buffer the pane has as
            // its tab.
            if let Some(view_state) = view_states.get_mut(&focused) {
                let buf_state = view_state.ensure_buffer_state(buffer_id);
                buf_state.viewport.line_wrap_enabled = true;
                buf_state.viewport.grid_wrap = true;
                buf_state.viewport.wrap_indent = false;
                if let Some(cols) = grid_cols {
                    buf_state.viewport.wrap_column = Some(cols);
                }
                buf_state.viewport.set_skip_ensure_visible();
                buf_state.show_line_numbers = false;
                buf_state.highlight_current_line = false;
            }
        }
    }

    /// Paint a live terminal pane's PTY grid into `content_rect` — the
    /// pane's own paint, run by the frame's host painter after the text pass
    /// drew the mirror (`shell_host::BodyPainter::pane`).
    ///
    /// `cursor_visible_if_active` controls whether the block cursor is
    /// painted at all: the frame passes `true` so a focused terminal in
    /// terminal mode blinks normally; an embed passes `false`, since it is
    /// not the input target. The cursor belongs to the focused split's live
    /// terminal only — other live splits mirror the same PTY.
    ///
    /// Window-local in every respect — reads `terminal_manager`,
    /// `terminal_link_hover` and `resources.theme` from `self`; the caller
    /// picks the window and has decided the pane is not in scroll-back.
    ///
    /// Returns the cursor's cell (column, row) in `content_rect` when the
    /// terminal's cursor is to be shown (the terminal shows it, in the focused
    /// live split) — painted into the cells only when `cursor_visible_if_active`.
    /// A web view draws it as its own caret instead, so it has one cursor,
    /// where the terminal's is.
    ///
    /// The program's images go over the grid: recorded for the outer
    /// terminal to draw when `images_to_screen` (the frame) and it can, else
    /// painted into the cells (see `terminal_images`).
    pub fn paint_terminal_grid(
        &self,
        buf: &mut ratatui::buffer::Buffer,
        split_id: crate::model::event::LeafId,
        buffer_id: BufferId,
        content_rect: ratatui::layout::Rect,
        cursor_visible_if_active: bool,
        images_to_screen: bool,
    ) -> Option<(u16, u16)> {
        let terminal_id = self.get_terminal_id(buffer_id)?;
        let handle = self.terminal_manager.get(terminal_id)?;
        let state = handle.state.lock().ok()?;
        let cursor_pos = state.cursor_position();
        let cursor_shown = state.cursor_visible()
            && split_id == self.effective_active_split()
            && self.focused_terminal_live();
        let cursor_visible = cursor_shown && cursor_visible_if_active;
        let (_, rows) = state.size();
        let mut content = Vec::with_capacity(rows as usize);
        for row in 0..rows {
            content.push(state.get_line(row));
        }
        let link_highlight = self
            .terminal_link_hover
            .as_ref()
            .and_then(|h| (h.buffer_id == buffer_id).then(|| (h.row, h.cols.clone())));
        ratatui::widgets::Widget::render(ratatui::widgets::Clear, content_rect, buf);
        // The pane's own colors (its host's, for a terminal the workspace
        // server runs; the theme's otherwise): what its program is told
        // when it asks, so the answer is what shows.
        let pane = state
            .pane_colors()
            .matched_to(&self.resources.terminal_colors.get());
        render::render_terminal_content(
            &content,
            cursor_pos,
            cursor_visible,
            content_rect,
            buf,
            &pane,
            link_highlight,
        );
        // Images last, and with the terminal unlocked: decoding one can take
        // a while, and the PTY reader must not wait for it.
        let draws = state.image_draws();
        let host = state.graphics_host().clone();
        if images_to_screen {
            host.record_held(state.held_images());
        }
        drop(state);
        crate::app::terminal_images::paint_pane_images(
            buf,
            content_rect,
            draws,
            &host,
            images_to_screen,
            Some(pane.background.into()),
        );
        // The cursor names a logical cell; on a row drawn reordered it is
        // shown where that cell went.
        let cursor_pos = match content.get(cursor_pos.1 as usize) {
            Some(row)
                if fresh_core::bidi::enabled()
                    && row.iter().any(|c| fresh_core::bidi::char_is_rtl(c.c)) =>
            {
                let glyphs: Vec<String> =
                    row.iter().map(|c| format!("{}{}", c.c, c.marks)).collect();
                let units: Vec<&str> = glyphs.iter().map(|s| s.as_str()).collect();
                match fresh_core::bidi::reorder_units(&units, false) {
                    Some(v) => match v.order.iter().position(|&l| l == cursor_pos.0 as usize) {
                        Some(vis) => (vis as u16, cursor_pos.1),
                        None => cursor_pos,
                    },
                    None => cursor_pos,
                }
            }
            _ => cursor_pos,
        };
        let inside = cursor_pos.0 < content_rect.width && cursor_pos.1 < content_rect.height;
        (cursor_shown && inside).then_some(cursor_pos)
    }

    /// Paint the program's images over a terminal pane in scroll-back, whose
    /// text pass drew `rows` into `content_rect` (`gutter` columns of it
    /// left of the text): each image where its rows are in the view, cropped
    /// to the pane, recorded for the outer terminal when `images_to_screen`
    /// as [`Self::paint_terminal_grid`] does.
    ///
    /// The view shows the terminal's backing file, laid out in rows of the
    /// grid's width, so the file bytes each row shows say which grid row it
    /// is (see `services::terminal::graphics::scrollback`).
    pub fn paint_terminal_scrollback_images(
        &self,
        buf: &mut ratatui::buffer::Buffer,
        buffer_id: BufferId,
        content_rect: ratatui::layout::Rect,
        rows: &[crate::app::types::ViewLineMapping],
        gutter: u16,
        images_to_screen: bool,
    ) {
        use crate::services::terminal::graphics::ViewRow;
        let Some(handle) = self
            .get_terminal_id(buffer_id)
            .and_then(|id| self.terminal_manager.get(id))
        else {
            return;
        };
        let view_rows: Vec<ViewRow> = rows
            .iter()
            .take(usize::from(content_rect.height))
            .enumerate()
            .filter(|(_, row)| !row.is_plugin_virtual)
            .map(|(i, row)| ViewRow {
                screen_row: i as u16,
                byte: row.first_source_byte().unwrap_or(row.line_end_byte) as u64,
            })
            .collect();
        let Ok(state) = handle.state.lock() else {
            return;
        };
        let draws = state.scrollback_image_draws(&view_rows);
        if draws.is_empty() {
            return;
        }
        let host = state.graphics_host().clone();
        if images_to_screen {
            host.record_held(state.held_images());
        }
        drop(state);
        let gutter = gutter.min(content_rect.width);
        let area = ratatui::layout::Rect {
            x: content_rect.x + gutter,
            width: content_rect.width - gutter,
            ..content_rect
        };
        let editor_bg = self.resources.theme.read().unwrap().editor_bg;
        crate::app::terminal_images::paint_pane_images(
            buf,
            area,
            draws,
            &host,
            images_to_screen,
            Some(editor_bg),
        );
    }
}

impl Editor {
    /// Whether the focused split is a live terminal (input goes to a PTY).
    /// Derived from the per-split scrollback source of truth; primarily used by
    /// tests and status rendering.
    pub fn is_terminal_mode(&self) -> bool {
        self.active_window().focused_terminal_live()
    }

    /// Check if keyboard capture is enabled in terminal mode (for testing)
    pub fn is_keyboard_capture(&self) -> bool {
        self.active_window().keyboard_capture
    }

    /// Set terminal jump_to_end_on_output config option (for testing)
    pub fn set_terminal_jump_to_end_on_output(&mut self, value: bool) {
        self.config_mut().terminal.jump_to_end_on_output = value;
    }

    /// Get read-only access to the active window's terminal manager
    /// (for testing). After Step 0d, terminal state lives on each
    /// window — this routes to the active one.
    pub fn terminal_manager(&self) -> &crate::services::terminal::TerminalManager {
        &self
            .windows
            .get(&self.active_window)
            .expect("active window must exist")
            .terminal_manager
    }

    /// Get read-only access to the active window's terminal backing
    /// files map (for testing).
    pub fn terminal_backing_files(
        &self,
    ) -> &std::collections::HashMap<crate::services::terminal::TerminalId, std::path::PathBuf> {
        &self
            .windows
            .get(&self.active_window)
            .expect("active window must exist")
            .terminal_backing_files
    }

    /// Get the currently active buffer ID
    pub fn active_buffer_id(&self) -> BufferId {
        self.active_buffer()
    }

    /// Get buffer content as a string (for testing)
    pub fn get_buffer_content(&self, buffer_id: BufferId) -> Option<String> {
        self.windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
            .and_then(|state| state.buffer.to_string())
    }

    // `render_terminal_splits` moved to `impl Window`. Active-window
    // callers reach it via `self.active_window().render_terminal_splits(...)`;
    // the picker preview path reaches it via the previewed window
    // directly, so the live PTY grid renders into the preview embed
    // without going through the active-window state.
}

/// Terminal rendering utilities
pub mod render {
    use crate::services::terminal::{PaneColors, TerminalCell};
    use ratatui::buffer::Buffer;
    use ratatui::layout::Rect;
    use ratatui::style::{Modifier, Style};

    /// Render terminal content to a ratatui buffer, in `pane`'s colors.
    #[allow(clippy::too_many_arguments)]
    pub fn render_terminal_content(
        content: &[Vec<TerminalCell>],
        cursor_pos: (u16, u16),
        cursor_visible: bool,
        area: Rect,
        buf: &mut Buffer,
        pane: &PaneColors,
        link_highlight: Option<(u16, std::ops::Range<usize>)>,
    ) {
        // Fill the rendered area with the pane's background first so any
        // cells past the PTY grid (e.g. transiently smaller than the rect
        // mid-resize) show it rather than leaking the host terminal's
        // default bg. Issue #1890.
        let ground = Style::default()
            .fg(pane.foreground.into())
            .bg(pane.background.into());
        buf.set_style(area, ground);

        for (row_idx, row) in content.iter().enumerate() {
            if row_idx as u16 >= area.height {
                break;
            }

            let y = area.y + row_idx as u16;

            // The outer terminal is told not to reorder (explicit bidi mode,
            // see `terminal_modes`), so the pane does what an implicit-mode
            // terminal would: each row is a left-to-right paragraph whose
            // right-to-left runs are drawn reversed (and mirrored). The
            // program still sees, and the cursor still names, logical cells.
            // Pre-scan so a row with no right-to-left text (nearly all of
            // them) costs no allocation.
            let visual = if fresh_core::bidi::enabled()
                && row.iter().any(|c| fresh_core::bidi::char_is_rtl(c.c))
            {
                let glyphs: Vec<String> =
                    row.iter().map(|c| format!("{}{}", c.c, c.marks)).collect();
                let units: Vec<&str> = glyphs.iter().map(|s| s.as_str()).collect();
                fresh_core::bidi::reorder_units(&units, false)
                    .map(|v| (v, fresh_ui::render::arabic_shaping::shape_units(&units)))
            } else {
                None
            };

            for vis_idx in 0..row.len() {
                let col_idx = visual.as_ref().map_or(vis_idx, |(v, _)| v.order[vis_idx]);
                let cell = &row[col_idx];
                let rtl_cell = visual.as_ref().is_some_and(|(v, _)| v.is_rtl_at(col_idx));
                let shaped = visual
                    .as_ref()
                    .and_then(|(_, s)| s.as_ref())
                    .map(|s| s[col_idx].as_str());
                if vis_idx as u16 >= area.width {
                    break;
                }

                let x = area.x + vis_idx as u16;

                // Build style from cell attributes. A cell without a color of
                // its own takes the pane's.
                let mut style = ground;
                if let Some(fg) = cell.fg {
                    style = style.fg(pane.drawn(fg));
                }
                if let Some(bg) = cell.bg {
                    style = style.bg(pane.drawn(bg));
                }

                // Apply modifiers
                if cell.bold {
                    style = style.add_modifier(Modifier::BOLD);
                }
                if cell.dim {
                    style = style.add_modifier(Modifier::DIM);
                }
                if cell.italic {
                    style = style.add_modifier(Modifier::ITALIC);
                }
                if cell.underline {
                    style = style.add_modifier(Modifier::UNDERLINED);
                }
                if cell.inverse {
                    style = style.add_modifier(Modifier::REVERSED);
                }

                // Ctrl+hover link highlight: underline the link span so it
                // reads as clickable.
                if let Some((link_row, ref cols)) = link_highlight {
                    if row_idx as u16 == link_row && cols.contains(&col_idx) {
                        style = style.add_modifier(Modifier::UNDERLINED);
                    }
                }

                // Check if this is the cursor position
                if cursor_visible
                    && row_idx as u16 == cursor_pos.1
                    && col_idx as u16 == cursor_pos.0
                {
                    style = style.add_modifier(Modifier::REVERSED);
                }

                let ch = if rtl_cell {
                    fresh_core::bidi::mirror(cell.c)
                } else {
                    cell.c
                };
                // The cell's combining marks (niqqud, harakat) go out with
                // its base character, as one grapheme in one cell.
                if let Some(s) = shaped {
                    let s = if rtl_cell {
                        fresh_core::bidi::mirror_str(s)
                    } else {
                        s.to_string()
                    };
                    buf.set_string(x, y, s, style);
                } else if cell.marks.is_empty() {
                    buf.set_string(x, y, ch.to_string(), style);
                } else {
                    buf.set_string(x, y, format!("{ch}{}", cell.marks), style);
                }
            }
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use ratatui::style::Color;

        #[test]
        fn cells_past_pty_grid_get_theme_bg() {
            // PTY grid is 2x2, render area is 4x3 — the cells outside
            // the grid must still carry the theme's terminal_bg so the
            // nostalgia theme's blue fully covers the terminal pane
            // (issue #1890).
            let area = Rect::new(0, 0, 4, 3);
            let mut buf = Buffer::empty(area);
            let row = vec![TerminalCell::default(), TerminalCell::default()];
            let content = vec![row.clone(), row];

            let pane = PaneColors {
                foreground: (255, 255, 85),
                background: (0, 0, 170),
                ..PaneColors::default()
            };

            render_terminal_content(&content, (0, 0), false, area, &mut buf, &pane, None);

            for y in area.top()..area.bottom() {
                for x in area.left()..area.right() {
                    assert_eq!(
                        buf[(x, y)].bg,
                        Color::Rgb(0, 0, 170),
                        "cell ({x}, {y}) bg should be the theme terminal_bg",
                    );
                }
            }
        }

        /// The Ctrl+hover link highlight underlines exactly the cells in the
        /// given (row, col-range) span and leaves the rest untouched.
        #[test]
        fn link_highlight_underlines_only_its_span() {
            // One 6-wide row of text "abcdef".
            let area = Rect::new(0, 0, 6, 1);
            let mut buf = Buffer::empty(area);
            let row: Vec<TerminalCell> = "abcdef"
                .chars()
                .map(|c| TerminalCell {
                    c,
                    ..Default::default()
                })
                .collect();
            let content = vec![row];

            render_terminal_content(
                &content,
                (0, 0),
                false,
                area,
                &mut buf,
                &PaneColors::default(),
                Some((0, 2..5)), // underline columns 2,3,4
            );

            for x in 0..area.width {
                let underlined = buf[(x, 0)].modifier.contains(Modifier::UNDERLINED);
                let expected = (2..5).contains(&(x as usize));
                assert_eq!(
                    underlined, expected,
                    "cell col {x} underline = {underlined}, expected {expected}",
                );
            }
        }
    }
}

/// Encode a mouse event in SGR format (modern protocol).
/// Format: CSI < Cb ; Cx ; Cy M (press) or CSI < Cb ; Cx ; Cy m (release)
fn encode_sgr_mouse(
    col: u16,
    row: u16,
    kind: crate::input::handler::TerminalMouseEventKind,
    modifiers: crossterm::event::KeyModifiers,
) -> Option<Vec<u8>> {
    use crate::input::handler::{TerminalMouseButton, TerminalMouseEventKind};

    // SGR uses 1-based coordinates
    let cx = col + 1;
    let cy = row + 1;

    // Build button code
    let (button_code, is_release) = match kind {
        TerminalMouseEventKind::Down(btn) => {
            let code = match btn {
                TerminalMouseButton::Left => 0,
                TerminalMouseButton::Middle => 1,
                TerminalMouseButton::Right => 2,
            };
            (code, false)
        }
        TerminalMouseEventKind::Up(btn) => {
            let code = match btn {
                TerminalMouseButton::Left => 0,
                TerminalMouseButton::Middle => 1,
                TerminalMouseButton::Right => 2,
            };
            (code, true)
        }
        TerminalMouseEventKind::Drag(btn) => {
            let code = match btn {
                TerminalMouseButton::Left => 32,   // 0 + 32 (motion flag)
                TerminalMouseButton::Middle => 33, // 1 + 32
                TerminalMouseButton::Right => 34,  // 2 + 32
            };
            (code, false)
        }
        TerminalMouseEventKind::Moved => (35, false), // 3 + 32 (no button + motion)
        // Wheel: buttons 4-7 are up, down, left and right.
        TerminalMouseEventKind::ScrollUp => (64, false),
        TerminalMouseEventKind::ScrollDown => (65, false),
        TerminalMouseEventKind::ScrollLeft => (66, false),
        TerminalMouseEventKind::ScrollRight => (67, false),
    };

    // Add modifier flags
    let mut cb = button_code;
    if modifiers.contains(crossterm::event::KeyModifiers::SHIFT) {
        cb += 4;
    }
    if modifiers.contains(crossterm::event::KeyModifiers::ALT) {
        cb += 8;
    }
    if modifiers.contains(crossterm::event::KeyModifiers::CONTROL) {
        cb += 16;
    }

    // Build escape sequence
    let terminator = if is_release { 'm' } else { 'M' };
    Some(format!("\x1b[<{};{};{}{}", cb, cx, cy, terminator).into_bytes())
}

/// Encode a mouse event in X10/normal format (legacy protocol).
/// Format: CSI M Cb Cx Cy (with 32 added to all values for ASCII safety)
fn encode_x10_mouse(
    col: u16,
    row: u16,
    kind: crate::input::handler::TerminalMouseEventKind,
    modifiers: crossterm::event::KeyModifiers,
) -> Option<Vec<u8>> {
    use crate::input::handler::{TerminalMouseButton, TerminalMouseEventKind};

    // X10 uses 1-based coordinates with 32 offset for ASCII safety
    // Maximum coordinate is 223 (255 - 32)
    let cx = (col.min(222) + 1 + 32) as u8;
    let cy = (row.min(222) + 1 + 32) as u8;

    // Build button code
    let button_code: u8 = match kind {
        TerminalMouseEventKind::Down(btn) | TerminalMouseEventKind::Drag(btn) => match btn {
            TerminalMouseButton::Left => 0,
            TerminalMouseButton::Middle => 1,
            TerminalMouseButton::Right => 2,
        },
        TerminalMouseEventKind::Up(_) => 3, // Release is button 3 in X10
        TerminalMouseEventKind::Moved => 3 + 32,
        // Wheel: buttons 4-7 are up, down, left and right.
        TerminalMouseEventKind::ScrollUp => 64,
        TerminalMouseEventKind::ScrollDown => 65,
        TerminalMouseEventKind::ScrollLeft => 66,
        TerminalMouseEventKind::ScrollRight => 67,
    };

    // Add modifier flags and motion flag for drag
    let mut cb = button_code;
    if matches!(kind, TerminalMouseEventKind::Drag(_)) {
        cb += 32; // Motion flag
    }
    if modifiers.contains(crossterm::event::KeyModifiers::SHIFT) {
        cb += 4;
    }
    if modifiers.contains(crossterm::event::KeyModifiers::ALT) {
        cb += 8;
    }
    if modifiers.contains(crossterm::event::KeyModifiers::CONTROL) {
        cb += 16;
    }

    // Add 32 offset for ASCII safety
    let cb = cb + 32;

    Some(vec![0x1b, b'[', b'M', cb, cx, cy])
}

#[cfg(test)]
mod mouse_encoding_tests {
    use super::{encode_sgr_mouse, encode_x10_mouse};
    use crate::input::handler::TerminalMouseEventKind;
    use crossterm::event::KeyModifiers;

    /// Encode at 0-based cell (9, 4), which both protocols report as 10;5.
    fn sgr(kind: TerminalMouseEventKind) -> String {
        String::from_utf8(encode_sgr_mouse(9, 4, kind, KeyModifiers::empty()).unwrap()).unwrap()
    }

    #[test]
    fn sgr_encodes_the_wheel_as_buttons_4_through_7() {
        // xterm's wheel buttons are 64 up, 65 down, 66 left, 67 right. The
        // horizontal pair had no encoding, so a horizontal wheel over a
        // mouse-tracking program was dropped before it reached the PTY.
        assert_eq!(sgr(TerminalMouseEventKind::ScrollUp), "\x1b[<64;10;5M");
        assert_eq!(sgr(TerminalMouseEventKind::ScrollDown), "\x1b[<65;10;5M");
        assert_eq!(sgr(TerminalMouseEventKind::ScrollLeft), "\x1b[<66;10;5M");
        assert_eq!(sgr(TerminalMouseEventKind::ScrollRight), "\x1b[<67;10;5M");
    }

    #[test]
    fn sgr_horizontal_wheel_carries_modifiers() {
        let bytes = encode_sgr_mouse(
            9,
            4,
            TerminalMouseEventKind::ScrollLeft,
            KeyModifiers::SHIFT | KeyModifiers::CONTROL,
        )
        .unwrap();
        // 66 + 4 (shift) + 16 (ctrl)
        assert_eq!(String::from_utf8(bytes).unwrap(), "\x1b[<86;10;5M");
    }

    #[test]
    fn x10_encodes_the_wheel_as_buttons_4_through_7() {
        // Same button numbers, biased by 32 like every other X10 field.
        let cb = |kind| encode_x10_mouse(9, 4, kind, KeyModifiers::empty()).unwrap()[3];
        assert_eq!(cb(TerminalMouseEventKind::ScrollUp), 64 + 32);
        assert_eq!(cb(TerminalMouseEventKind::ScrollDown), 65 + 32);
        assert_eq!(cb(TerminalMouseEventKind::ScrollLeft), 66 + 32);
        assert_eq!(cb(TerminalMouseEventKind::ScrollRight), 67 + 32);
    }
}

impl crate::app::window::Window {
    /// Get cursor position for a buffer (for testing)
    pub fn get_cursor_position(&self, buffer_id: BufferId) -> Option<usize> {
        // Find cursor from any split view state that has this buffer
        self.split_view_states()
            .values()
            .find_map(|vs| {
                if vs.has_buffer_state(buffer_id) {
                    Some(vs.buffer_state(buffer_id)?.cursors.primary().position)
                } else {
                    None
                }
            })
            .or_else(|| {
                // Fallback: check active cursors
                self.split_view_states()
                    .values()
                    .map(|vs| vs.buffer_tab_state().cursors.primary().position)
                    .next()
            })
    }
}
