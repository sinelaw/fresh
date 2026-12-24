//! Plain accessor methods on `Editor`.
//!
//! Configuration getters, key-translator/time-source/event-broadcaster
//! handles, LSP / completion / update query helpers, mode registry
//! access, status/warning log setup, and the per-frame timer-check
//! methods (mouse hover / semantic highlight / diagnostic pull /
//! completion trigger).
//!
//! These are mostly small `&self` queries that read a single field;
//! grouping them together keeps mod.rs focused on the central
//! orchestration.

use super::*;
use crate::app::board_motion::BoardMotions as _;
use crate::app::tree_move_preview::TreeMovePreviews as _;

impl Editor {
    /// Get a reference to the async bridge (if available)
    pub fn async_bridge(&self) -> Option<&AsyncBridge> {
        self.async_bridge.as_ref()
    }

    /// Get a reference to the config
    pub fn config(&self) -> &Config {
        &self.config
    }

    /// Get a mutable reference to the config.
    ///
    /// Routes through `Arc::make_mut`: if the plugin state snapshot (or any
    /// other reader) still holds an `Arc` to the current value, this
    /// CoW-clones so existing readers observe a stable value and the next
    /// snapshot refresh sees a new pointer. `Arc<T>` has no `DerefMut`, so
    /// the only way to mutate through `self.config` is via this accessor —
    /// there is no code path that can silently leave a reader with stale
    /// data.
    ///
    /// Window-side reads (`Window::config()`) read a *separate* Arc clone
    /// stashed in `WindowResources`. Mutations through `config_mut`
    /// therefore leave window clones stale until [`Editor::sync_windows_config`]
    /// runs. Callers that mutate a config field which Window code reads
    /// (e.g. `editor.line_wrap`, `editor.enable_inlay_hints`,
    /// `languages`, etc.) must call `sync_windows_config()` afterwards.
    /// `set_config` does this automatically.
    pub fn config_mut(&mut self) -> &mut Config {
        Arc::make_mut(&mut self.config)
    }

    /// Replace the config wholesale. Used by the "reload config" path and
    /// by tests that want to swap in a freshly-parsed file. Constructs a
    /// fresh `Arc`, so any snapshot that still holds the old value sees
    /// the pointer move and will reserialize on the next refresh.
    ///
    /// Also propagates the new `Arc` to every window's
    /// `resources.config`, so window-scoped reads see the swap.
    pub fn set_config(&mut self, new_config: Config) {
        self.config = Arc::new(new_config);
        self.sync_windows_config();
    }

    /// Propagate `self.config` to every window's `resources.config` so
    /// window-side reads (`Window::config()`) see the latest value.
    /// `Arc::clone` is cheap, so this is a constant-time fanout per
    /// window. Called from `set_config` and at the end of any
    /// `config_mut()`-driven mutation that affects window-read fields.
    pub(crate) fn sync_windows_config(&mut self) {
        let cfg = self.config.clone();
        for w in self.windows.values_mut() {
            w.resources.config = cfg.clone();
        }
    }

    /// Replace the cached raw user config. Like `set_config`, constructs
    /// a fresh `Arc` so the plugin snapshot notices the change.
    pub(crate) fn set_user_config_raw(&mut self, value: serde_json::Value) {
        self.user_config_raw = Arc::new(value);
    }

    /// Mutable access to the active window's merged diagnostics map.
    /// Routes through `Arc::make_mut`, which CoW-clones while the
    /// plugin snapshot still holds the old map — readers never
    /// observe an in-place mutation.
    pub(crate) fn stored_diagnostics_mut(
        &mut self,
    ) -> &mut HashMap<String, Vec<lsp_types::Diagnostic>> {
        Arc::make_mut(&mut self.active_window_mut().stored_diagnostics)
    }

    /// Mutable access to the active window's folding-ranges map.
    /// Same `Arc::make_mut` CoW pattern as `stored_diagnostics_mut`.
    pub(crate) fn stored_folding_ranges_mut(
        &mut self,
    ) -> &mut HashMap<String, Vec<lsp_types::FoldingRange>> {
        Arc::make_mut(&mut self.active_window_mut().stored_folding_ranges)
    }

    /// Get a reference to the key translator (for input calibration)
    pub fn key_translator(&self) -> &crate::input::key_translator::KeyTranslator {
        &self.key_translator
    }

    /// Get a reference to the time source
    pub fn time_source(&self) -> &SharedTimeSource {
        &self.time_source
    }

    /// Emit a control event
    pub fn emit_event(&self, name: impl Into<String>, data: serde_json::Value) {
        self.event_broadcaster.emit_named(name, data);
    }

    /// Send a response to a plugin for an async operation
    pub(super) fn send_plugin_response(&self, response: fresh_core::api::PluginResponse) {
        self.plugin_manager
            .read()
            .unwrap()
            .deliver_response(response);
    }

    // `take_pending_semantic_token_request` and
    // `take_pending_semantic_token_range_request` live on `impl Window`
    // — call them via `self.active_window_mut()`.

    /// Get the formatted keybinding for a specific action (for display in messages)
    /// Returns None if no keybinding is found for the action
    pub fn get_keybinding_for_action(&self, action_name: &str) -> Option<String> {
        self.keybindings
            .read()
            .unwrap()
            .find_keybinding_for_action(action_name, self.active_window().key_context.clone())
    }

    /// Get immutable access to the mode registry
    pub fn mode_registry(&self) -> &ModeRegistry {
        &self.mode_registry
    }

    /// Get the currently active buffer ID.
    ///
    /// This is derived from the split manager (single source of truth).
    /// The editor always has at least one buffer, so this never fails.
    ///
    /// When the active split has a buffer-group tab as its active target
    /// (`Shown::Group`), this returns the buffer of the
    /// currently-focused inner panel — so that input routing, command palette
    /// context, buffer mode, and other "what is the user looking at" queries
    /// resolve to the panel the user is actually interacting with rather than
    /// the split's background leaf buffer.
    ///
    /// The override only takes effect if the inner panel's buffer is still
    /// live in `self.buffers`; otherwise it falls back to the main split's
    /// leaf buffer so callers never see a stale/freed buffer id.
    #[inline]
    pub fn active_buffer(&self) -> BufferId {
        let (_, buf) = self.effective_active_pair();
        buf
    }

    /// The split id whose `SplitViewState` owns the currently-focused
    /// cursors/viewport/buffer state. For a regular split this is just
    /// `split_manager.active_split()`. For a split that has a group tab
    /// active, this returns the focused inner panel's leaf id (which
    /// lives in `split_view_states` even though it's not in the main
    /// split tree).
    #[inline]
    pub fn effective_active_split(&self) -> crate::model::event::LeafId {
        let (split, _) = self.effective_active_pair();
        split
    }

    /// Resolve the effective (split, buffer) pair for the currently-focused
    /// target. This is the single source of truth — both `active_buffer` and
    /// `effective_active_split` derive from it so they can never disagree.
    ///
    /// Returned invariant: `split_view_states[split]` exists, it shows the
    /// returned buffer id, `self.buffers` contains the returned buffer id,
    /// and the split keeps a view state for it. Consequently the mutation
    /// path in `apply_event_to_active_buffer` (which reads the split's state
    /// for that buffer) is always well-defined for the returned pair.
    ///
    /// While the active pane shows a group the pair is one of its panels,
    /// never the buffer behind the group (`Window::effective_active_pair`).
    #[inline]
    fn effective_active_pair(&self) -> (crate::model::event::LeafId, BufferId) {
        self.active_window().effective_active_pair()
    }

    /// Get the mode name for the active buffer.
    ///
    /// Resolution order:
    ///   1. The buffer's own virtual-buffer mode, if it has one.
    ///   2. The mode declared by the buffer-group containing this
    ///      buffer (e.g. a `git-log` group's keybindings apply to its
    ///      panels regardless of whether each panel is a virtual
    ///      buffer or a file-backed one — `openFileStreaming` produces
    ///      the latter for streaming detail panels).
    pub fn active_buffer_mode(&self) -> Option<&str> {
        self.buffer_mode(self.active_buffer())
    }

    /// The plugin mode a buffer of the active window resolves its keys
    /// against: its own virtual mode, else its buffer group's.
    pub fn buffer_mode(&self, buffer_id: fresh_core::BufferId) -> Option<&str> {
        let win = self.active_window();
        if let Some(mode) = win
            .buffer_metadata
            .get(&buffer_id)
            .and_then(|meta| meta.virtual_mode())
        {
            return Some(mode);
        }
        let group_id = win.buffer_to_group.get(&buffer_id).copied()?;
        win.buffer_groups.get(&group_id).map(|g| g.mode.as_str())
    }

    /// Check if the active buffer is read-only
    pub fn is_active_buffer_read_only(&self) -> bool {
        if let Some(metadata) = self
            .active_window()
            .buffer_metadata
            .get(&self.active_buffer())
        {
            if metadata.read_only {
                return true;
            }
            // Also check if the mode is read-only
            if let Some(mode_name) = metadata.virtual_mode() {
                return self.mode_registry.is_read_only(mode_name);
            }
        }
        false
    }

    // `mark_buffer_read_only` lives on `impl Window` — call it via
    // `self.active_window_mut().mark_buffer_read_only(buffer_id, ro)`.

    /// Get the effective mode for the active buffer.
    ///
    /// The first of, in order: the buffer's own mode (virtual buffers), the
    /// active window's editor mode, and the editor-wide input mode. So a
    /// search-replace panel isn't hijacked by a window mode or vi, a
    /// window-scoped mode (flash's labels) outranks vi in its own window
    /// only, and vi holds wherever nothing more specific does.
    ///
    /// A mounted panel's keymap is not in this answer: a dock or floating
    /// panel names its own (`panel_keymap`), and never borrows this one.
    pub fn effective_mode(&self) -> Option<&str> {
        self.active_buffer_mode().or(self.window_or_input_mode())
    }

    /// The mode beneath the buffer's: the active window's editor mode, else
    /// the editor-wide input mode.
    pub(crate) fn window_or_input_mode(&self) -> Option<&str> {
        self.active_window()
            .editor_mode
            .as_deref()
            .or(self.input_mode.as_deref())
    }

    // `has_active_lsp_progress`, `get_lsp_progress`, and
    // `is_lsp_server_ready` live on `impl Window` — call them via
    // `self.active_window().has_active_lsp_progress()` etc.

    /// Read-only view of the editor-wide popup stack.
    ///
    /// `global_popups` itself is `pub(crate)` so its internals stay
    /// private to the app module; tests need to inspect its depth /
    /// contents to verify "no two popups stacked across the buffer-
    /// local and global stacks" invariants (e.g. issue 1 of the LSP
    /// indicator-click bugs), so we expose an immutable accessor here.
    pub fn global_popups(&self) -> &crate::view::popup::PopupManager {
        &self.global_popups
    }

    /// Whether time alone owes a frame, asked by the TUI loop and the GUI
    /// each pass:
    /// - an animation, and the one frame after it ends (`take_settle_frame`):
    ///   the last frame was the effect's own composite, and nothing else
    ///   asks for the frame that paints the true content underneath;
    /// - the LSP `$/progress` spinner, which is wall-clock-derived;
    /// - a wheel gesture or drag autoscroll with lines still to go;
    /// - a redraw deadline that has come ([`Self::owed_redraw_deadline`]);
    /// - terminal tabs, which auto-name from their foreground process.
    pub fn owes_frame(&mut self, last_render_started: std::time::Instant) -> bool {
        let animating = self.active_window().animations.is_active()
            || self.active_window_mut().animations.take_settle_frame();
        let scrolling = self.has_pending_wheel_scroll() || self.has_drag_autoscroll();
        animating
            || scrolling
            || self.active_window().has_active_lsp_progress()
            || self
                .owed_redraw_deadline(last_render_started)
                .is_some_and(|deadline| std::time::Instant::now() >= deadline)
            || self.terminal_titles_need_poll()
    }

    /// The redraw deadline still owed a frame. A deadline owes exactly one
    /// frame: the first to begin at or after it. Once that frame has begun
    /// the deadline is served, whether or not its source cleared it (the
    /// occurrence-highlight debounce of a buffer switched away from is
    /// cleared only when that buffer next renders).
    pub fn owed_redraw_deadline(
        &self,
        last_render_started: std::time::Instant,
    ) -> Option<std::time::Instant> {
        self.next_periodic_redraw_deadline()
            .filter(|deadline| *deadline > last_render_started)
    }

    /// The earliest wall-clock deadline at which the main event loop
    /// needs to wake up and re-render, *purely because of internal
    /// time-driven UI elements* (animations, the LSP status-bar
    /// spinner). Returns `None` when no time-driven UI is in flight —
    /// the loop can sleep until the next user / async event without
    /// missing a frame.
    ///
    /// The `Some` case includes the LSP-progress spinner: its glyph
    /// is computed from `SystemTime::now() / 100ms`, so the loop has
    /// to wake at ~100ms cadence to actually advance it. Without
    /// this signal, the indicator would only tick when an unrelated
    /// event caused a frame, and the user would see a "frozen"
    /// spinner whenever the server stopped emitting `$/progress`
    /// (e.g. died externally — see #1941 issue 3).
    pub fn next_periodic_redraw_deadline(&self) -> Option<std::time::Instant> {
        let lsp_progress_deadline = if self.active_window().has_active_lsp_progress() {
            // 100ms matches the spinner-glyph period in
            // `lsp_status::compose_lsp_status`.
            Some(std::time::Instant::now() + std::time::Duration::from_millis(100))
        } else {
            None
        };
        let anim_deadline = self.active_window().animations.next_deadline();
        // Paste-pending deadline: the editor tick falls back to the
        // internal clipboard if the async arboard read doesn't return
        // by this point. Including it here makes the main loop wake
        // exactly when the timeout needs to fire, so a hung clipboard
        // owner can't block the UI past `PASTE_ASYNC_DEADLINE`.
        let paste_deadline = self.next_paste_deadline();
        // Note: the terminal-title poll deadline is intentionally NOT folded
        // in here. This deadline path caps the loop's wait to one frame
        // (~16ms) for smooth animation, which would turn the ~1s title poll
        // into a 60Hz busy loop. The loop's existing 50ms idle poll is fine
        // granularity to notice `terminal_titles_need_poll` going true.
        // A wheel gesture walking its remaining lines needs a frame per
        // line; without this the walk would stall on an idle loop.
        let wheel_deadline = self.pending_wheel_scroll_deadline();
        // A drag held past a list's edge scrolls it a step at a time, and
        // held still it produces no input to wake the loop.
        let drag_deadline = self.drag_autoscroll_deadline();
        // The occurrence highlight's debounce. It is applied inside a render
        // and only once its delay has elapsed, so like the spinner above it
        // needs the loop to come back for it: with the editor idle after a
        // cursor move there is no next frame, and the highlight stayed armed
        // until an unrelated event forced one — which is why it appeared to
        // jump on the next keystroke. Across every buffer in the window, not
        // just the active one: each rendered split runs its own update.
        let highlight_deadline = self
            .active_window()
            .buffers
            .iter()
            .filter_map(|(_, state)| state.reference_highlight_overlay.next_deadline())
            .min();
        // A drop's move preview types a character at a time, and what it was
        // holding back (a confirmation, a plugin's filing) is due when it ends.
        let move_preview_deadline = [
            self.explorer_move_preview_deadline(),
            self.tree_move_previews_deadline(),
            self.board_motion_deadline(),
        ]
        .into_iter()
        .flatten()
        .min();
        // A macro replay parked on a plugin step resumes from the loop, so the
        // loop has to come straight back rather than sleep its idle poll.
        let macro_replay_deadline = self.macro_replay_parked().then(std::time::Instant::now);
        // Likewise keys held behind a plugin handler (`plugin_key_hold`).
        #[cfg(feature = "plugins")]
        let macro_replay_deadline = macro_replay_deadline
            .or_else(|| self.holds_keys_for_plugin().then(std::time::Instant::now));
        // Images held by terminals on screen but not yet sent to the outer
        // kitty go one a frame, so each one left asks for the next frame.
        let images_ahead_deadline = self
            .terminal_images
            .wants_frame()
            .then(std::time::Instant::now);
        [
            lsp_progress_deadline,
            anim_deadline,
            macro_replay_deadline,
            images_ahead_deadline,
            move_preview_deadline,
            paste_deadline,
            wheel_deadline,
            drag_deadline,
            highlight_deadline,
        ]
        .into_iter()
        .flatten()
        .min()
    }

    /// Earliest time a terminal tab needs its foreground-process title
    /// re-polled, across all windows. `None` when no window has an
    /// auto-named (non-explicit) terminal. Drives the event loop's periodic
    /// wakeups so a tab reflects a command that starts or exits while the
    /// UI is otherwise idle (the render that follows runs
    /// `Window::sync_terminal_titles`).
    pub fn terminal_title_poll_deadline(&self) -> Option<std::time::Instant> {
        if !self.config.editor.terminal_auto_title {
            return None;
        }
        let mut earliest: Option<std::time::Instant> = None;
        for window in self.windows.values() {
            let has_auto = window
                .terminal_buffers
                .keys()
                .any(|b| !window.terminal_explicit_titles.contains(b));
            if !has_auto {
                continue;
            }
            let deadline = match window.terminal_fg_poll_at {
                Some(last) => last + crate::app::terminal::FG_POLL_INTERVAL,
                None => std::time::Instant::now(),
            };
            earliest = Some(earliest.map_or(deadline, |e| e.min(deadline)));
        }
        earliest
    }

    /// Whether a terminal tab is due for a foreground-process title poll
    /// (its deadline has passed). The event loop ORs this into its
    /// `needs_render` decision so the periodic wakeup actually paints a
    /// frame, matching how animations and the LSP spinner are handled.
    pub fn terminal_titles_need_poll(&self) -> bool {
        self.terminal_title_poll_deadline()
            .is_some_and(|d| d <= std::time::Instant::now())
    }

    /// Get stored LSP diagnostics (for testing and external access)
    /// Returns a reference to the diagnostics map keyed by file URI
    pub fn get_stored_diagnostics(&self) -> &HashMap<String, Vec<lsp_types::Diagnostic>> {
        &self.active_window().stored_diagnostics
    }

    /// Check if an update is available
    pub fn is_update_available(&self) -> bool {
        self.update_checker
            .as_ref()
            .map(|c| c.is_update_available())
            .unwrap_or(false)
    }

    /// Get the latest version string if an update is available
    pub fn latest_version(&self) -> Option<&str> {
        self.update_checker
            .as_ref()
            .and_then(|c| c.latest_version())
    }

    /// Get the cached release check result (for shutdown notification)
    pub fn get_update_result(
        &self,
    ) -> Option<&crate::services::release_checker::ReleaseCheckResult> {
        self.update_checker
            .as_ref()
            .and_then(|c| c.get_cached_result())
    }

    /// Set a custom update checker (for testing)
    ///
    /// This allows injecting a custom PeriodicUpdateChecker that points to a mock server,
    /// enabling E2E tests for the update notification UI.
    #[doc(hidden)]
    pub fn set_update_checker(
        &mut self,
        checker: crate::services::release_checker::PeriodicUpdateChecker,
    ) {
        self.update_checker = Some(checker);
    }

    /// Configure LSP server for a specific language
    pub fn set_lsp_config(&mut self, language: String, config: Vec<LspServerConfig>) {
        let __active_id = self.active_window.clone();
        if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
            lsp.set_language_configs(language, config);
        }
    }

    // `running_lsp_servers`, `pending_completion_requests_count`,
    // `completion_items_count`, `initialized_lsp_server_count`, and
    // `shutdown_lsp_server` live on `impl Window` — call them via
    // `self.active_window()` / `self.active_window_mut()`.

    /// Set up warning log monitoring
    ///
    /// When warnings/errors are logged, they will be written to the specified path
    /// and the editor will be notified via the receiver.
    pub fn set_warning_log(&mut self, receiver: std::sync::mpsc::Receiver<()>, path: PathBuf) {
        self.warning_log = Some((receiver, path));
    }

    /// Set the status message log path
    pub fn set_status_log_path(&mut self, path: PathBuf) {
        self.status_log_path = Some(path);
    }

    /// Attach `authority` to the project the active window is showing.
    ///
    /// The window already showing that project is re-pointed in place, or a
    /// new one opens; every other window keeps its machine. Nothing is torn
    /// down, so the plugin that asked is not reloaded. Returns the window the
    /// backend landed on.
    pub fn install_authority(
        &mut self,
        authority: crate::services::authority::Authority,
    ) -> fresh_core::WindowId {
        let root = self.working_dir().to_path_buf();
        let connection =
            std::sync::Arc::new(crate::services::authority::Connection::plain(authority));
        self.attach_connection_at(connection, root)
    }

    /// Attach an authority that owns a live connection, at `working_dir`.
    ///
    /// The keepalive rides inside the connection, so the transport closes when
    /// the last window using it does. Unlike [`Self::install_authority`] this
    /// re-roots at the remote workspace, since the local path does not exist
    /// there. Returns the window the backend landed on, usually a new one.
    pub fn install_authority_with_keepalive(
        &mut self,
        authority: crate::services::authority::Authority,
        keepalive: Box<dyn std::any::Any + Send>,
        working_dir: std::path::PathBuf,
    ) -> fresh_core::WindowId {
        let connection = std::sync::Arc::new(crate::services::authority::Connection {
            authority,
            keepalive: std::sync::Mutex::new(Some(keepalive)),
        });
        self.attach_connection_at(connection, working_dir)
    }

    /// Detach: put the active window back on a plain local backend, in place.
    /// Going through [`Self::install_authority`] could re-home onto another
    /// window sharing the root and lose the session the user is looking at.
    pub fn clear_authority(&mut self) {
        // Reuse the editor's live trust handle so the restored local authority
        // is gated by the same workspace-trust state.
        let trust = std::sync::Arc::clone(&self.authority().workspace_trust);
        let env = std::sync::Arc::clone(&self.authority().env_provider);
        // Detaching returns this session to a plain local backend; clear its
        // persisted spec so a later restore doesn't try to reconnect a
        // backend the user explicitly left.
        self.active_window_mut().authority_spec =
            crate::services::authority::SessionAuthoritySpec::Local;
        let active = self.active_window.clone();
        let connection = std::sync::Arc::new(crate::services::authority::Connection::plain(
            crate::services::authority::Authority::local(trust, env),
        ));
        self.set_session_connection(active.clone(), connection);
        // The terminals are still shells inside the container just left; move them.
        self.move_window_terminals_to_its_authority(active);
        self.prune_connections();
    }

    /// Directly replace the active authority without triggering a
    /// restart. Intended for the post-construction wiring in `main.rs`
    /// only, where the editor is still being set up and there is no
    /// user-visible state to preserve. Do not call this from the event
    /// loop — use `install_authority` for that.
    ///
    /// Also refreshes the plugin state snapshot so hooks that fire after
    /// this call (notably `plugins_loaded`, fired by `main.rs` right
    /// after `set_boot_authority`) see the real `authority_label` instead
    /// of the empty string the temporary `Authority::local()` carried
    /// during construction.
    pub fn set_boot_authority(
        &mut self,
        connection: std::sync::Arc<crate::services::authority::Connection>,
    ) {
        // The installed authority belongs to the *active/owning* session only
        // — the backend for the working-dir project the attach (or
        // `fresh user@host` launch) re-rooted at. Background windows are
        // distinct projects and must NOT inherit it; each gets its **own**
        // fresh local authority (its own trust + env scoped to its root), so
        // trusting/activating in the active project never leaks into them. The
        // active window owns `authority`; per-window LSP backends are
        // re-pointed from whatever authority that window will own.
        let active_id = self.active_window.clone();
        let bg_roots: Vec<(fresh_core::WindowId, std::path::PathBuf, bool)> = self
            .windows
            .iter()
            .filter(|(id, _)| **id != active_id)
            .map(|(id, w)| {
                let local = matches!(
                    w.authority_spec,
                    crate::services::authority::SessionAuthoritySpec::Local
                );
                (id.clone(), w.root.clone(), local)
            })
            .collect();
        let active_root = self.active_window().root.clone();
        // (root → its own fresh local connection) for every background window.
        let mut installs: Vec<(
            fresh_core::WindowId,
            std::sync::Arc<crate::services::authority::Connection>,
        )> = Vec::with_capacity(bg_roots.len() + 1);
        for (id, root, local) in bg_roots {
            let scope = self.session_scope_for(&root);
            let connection = crate::services::authority::Connection::plain(
                crate::services::authority::Authority::local_scoped(scope),
            );
            // A remote session not connected yet holds a placeholder until
            // it is (`promote_dormant_remote`, a reconnect).
            let held = std::sync::Arc::clone(&self.windows[&id].connection);
            let connection = if local {
                self.adopt_connection_in_place_of(
                    &held,
                    std::sync::Arc::new(connection),
                    &root,
                    &id,
                )
            } else {
                self.release_connection(&held);
                self.open_connection(connection)
            };
            installs.push((id, connection));
        }
        let held = std::sync::Arc::clone(&self.active_window().connection);
        let active_connection = if std::sync::Arc::ptr_eq(&held, &connection) {
            connection
        } else {
            self.adopt_connection_in_place_of(&held, connection, &active_root, &active_id)
        };
        drop(held);
        installs.push((active_id, active_connection));
        // Re-point each window's LSP backend, then give the window its connection.
        for (id, connection) in installs {
            if let Some(w) = self.windows.get_mut(&id) {
                w.set_connection(connection);
            }
        }
        // Re-point quick-open's file provider at the now-active backend (the
        // provider captured the previous authority's filesystem + spawner).
        let (fs, sp) = {
            let a = &self.active_window().authority();
            (a.filesystem.clone(), a.process_spawner.clone())
        };
        self.quick_open_registry.set_file_backends(fs, sp);
        #[cfg(feature = "plugins")]
        {
            self.update_plugin_state_snapshot();
            // Notify plugins so they can re-register state-gated commands
            // (e.g. devcontainer `Attach` only when not attached).
            let label = self.active_window().authority().display_label.clone();
            self.plugin_manager.read().unwrap().run_hook(
                "authority_changed",
                crate::services::plugins::hooks::HookArgs::AuthorityChanged { label },
            );
        }
    }

    /// The active window's id. The active session under the (in-progress)
    /// per-session model; today pinned to the single window.
    pub fn active_window_id(&self) -> fresh_core::WindowId {
        self.active_window.clone()
    }

    /// Swap a *single* session's (window's) authority without a restart —
    /// the per-session counterpart to [`Self::set_boot_authority`], which
    /// fans one authority across every window at boot.
    ///
    /// Updates that window's `resources.authority` and re-points its LSP
    /// backend (long-running spawner, path translation, trust); when the
    /// window is the active one, mirrors into the editor-wide `authority`
    /// cache the rest of the editor reads and fires the `authority_changed`
    /// hook. This is the activation primitive a per-session attach (the
    /// planned `attachRemoteAgent` op, and the Orchestrator session-swap)
    /// builds on, and the seam that lets distinct windows hold distinct
    /// authorities concurrently (`AUTHORITY_DESIGN.md` §"Evolution:
    /// per-session authority").
    ///
    /// Caveat — why production attach still goes through the destructive
    /// `install_authority` restart: like `set_boot_authority`, this does
    /// not invalidate per-buffer captured filesystem handles or terminals
    /// opened under the previous authority. Hot-swapping those safely is
    /// the remaining per-window cache-invalidation work gated on the live
    /// multi-session migration; until it lands, this method is the
    /// infrastructure seam, exercised by tests and the activation path,
    /// not yet the user-facing attach.
    /// Set a session's **backend spec** — the persisted descriptor of how to
    /// rebuild/reconnect its backend ([`SessionAuthoritySpec`]). Independent of
    /// the live [`Authority`]: a session is *dormant* when its spec is remote
    /// but its live authority is the local placeholder (no keepalive), which is
    /// what `reconnect_dormant_session_if_needed` acts on. Set by the install
    /// points (`setAuthority`, born-attached attach) and on restore.
    pub fn set_session_authority_spec(
        &mut self,
        window_id: fresh_core::WindowId,
        spec: crate::services::authority::SessionAuthoritySpec,
    ) {
        if let Some(w) = self.windows.get_mut(&window_id) {
            w.authority_spec = spec;
        }
    }

    /// Re-point a window at a plain (local or container) authority.
    pub fn set_session_authority(
        &mut self,
        window_id: fresh_core::WindowId,
        authority: crate::services::authority::Authority,
    ) {
        self.set_session_connection(
            window_id,
            std::sync::Arc::new(crate::services::authority::Connection::plain(authority)),
        );
    }

    /// Re-point a window at `connection`. The connection carries its own
    /// keepalive, so a reconnect installs backend and carrier in one move.
    pub fn set_session_connection(
        &mut self,
        window_id: fresh_core::WindowId,
        connection: std::sync::Arc<crate::services::authority::Connection>,
    ) {
        let Some((root, held)) = self
            .windows
            .get(&window_id)
            .map(|w| (w.root.clone(), std::sync::Arc::clone(&w.connection)))
        else {
            return;
        };
        if std::sync::Arc::ptr_eq(&held, &connection) {
            return;
        }
        let connection = self.adopt_connection_in_place_of(&held, connection, &root, &window_id);
        // The window's is the last reference: the prune below closes it.
        drop(held);
        let is_active = self.active_window == window_id;
        if let Some(w) = self.windows.get_mut(&window_id) {
            w.set_connection(connection);
        }
        // Close what the window let go of, here so no call site can forget.
        self.prune_connections();
        if is_active {
            // The active backend *is* this window's authority now — re-point
            // quick-open's file provider at it (same stale-capture fix).
            let (fs, sp) = {
                let a = &self.active_window().authority();
                (a.filesystem.clone(), a.process_spawner.clone())
            };
            self.quick_open_registry.set_file_backends(fs, sp);
            #[cfg(feature = "plugins")]
            {
                self.update_plugin_state_snapshot();
                let label = self.active_window().authority().display_label.clone();
                self.plugin_manager.read().unwrap().run_hook(
                    "authority_changed",
                    crate::services::plugins::hooks::HookArgs::AuthorityChanged { label },
                );
            }
        }
    }

    /// How many connections this editor has open, shared ones counted once.
    pub fn open_connection_count(&self) -> usize {
        self.connections.len()
    }

    /// The display label of every open connection, sorted; `local` for the unlabelled one.
    pub fn open_connection_labels(&self) -> Vec<String> {
        let mut labels: Vec<String> = self
            .connections
            .iter()
            .map(|(_, c)| {
                let label = c.authority.display_label.clone();
                if label.is_empty() {
                    "local".to_string()
                } else {
                    label
                }
            })
            .collect();
        labels.sort();
        labels
    }

    /// Open a connection: register it and hand back the `Arc` to store.
    pub(crate) fn open_connection(
        &mut self,
        connection: crate::services::authority::Connection,
    ) -> std::sync::Arc<crate::services::authority::Connection> {
        self.connections.register(connection).1
    }

    /// The connection of a window at `root` — the registry's workspace
    /// `stable_id`, when it is one — : `connection` (any backend) as a
    /// client of the editor's workspace server, registered. The same
    /// `Arc` twice is a no-op.
    pub(crate) fn adopt_connection(
        &mut self,
        connection: std::sync::Arc<crate::services::authority::Connection>,
        root: &std::path::Path,
        stable_id: &fresh_core::WindowId,
    ) -> std::sync::Arc<crate::services::authority::Connection> {
        let connection = crate::workspace_server::editor_client::serve(
            connection,
            &self.workspace_server,
            root,
            stable_id,
            Some(&self.config),
        );
        self.connections.share(connection).1
    }

    /// [`Self::adopt_connection`] for a window that held `held` until now
    /// (its backend reconnected, or it moved to another): it takes up its
    /// new workspace in place of the one `held` served it.
    pub(crate) fn adopt_connection_in_place_of(
        &mut self,
        held: &crate::services::authority::Connection,
        connection: std::sync::Arc<crate::services::authority::Connection>,
        root: &std::path::Path,
        stable_id: &fresh_core::WindowId,
    ) -> std::sync::Arc<crate::services::authority::Connection> {
        let connection = crate::workspace_server::editor_client::serve_in_place_of(
            held,
            connection,
            &self.workspace_server,
            root,
            stable_id,
            Some(&self.config),
        );
        self.connections.share(connection).1
    }

    /// A window lets `connection` go: its workspace on the editor's
    /// workspace server is released ([`editor_client::release`]). Hands
    /// back the backend it was served over, for the window to take
    /// elsewhere; none for a connection that is not a client of the server.
    ///
    /// [`editor_client::release`]: crate::workspace_server::editor_client::release
    pub(crate) fn release_connection(
        &self,
        connection: &crate::services::authority::Connection,
    ) -> Option<std::sync::Arc<crate::services::authority::Connection>> {
        crate::workspace_server::editor_client::release(connection)
    }

    /// Register the connections of windows built before the registry existed.
    pub(crate) fn adopt_existing_window_connections(&mut self) {
        let held: Vec<_> = self
            .windows
            .values()
            .map(|w| std::sync::Arc::clone(&w.connection))
            .collect();
        for connection in held {
            self.connections.share(connection);
        }
    }

    /// Close the connections nothing refers to any more.
    pub(crate) fn prune_connections(&mut self) {
        let closed = self.connections.prune();
        if closed > 0 {
            tracing::debug!("closed {closed} connection(s) nothing was using");
        }
    }

    /// Whether `window_id` is on its remote backend (SSH, Kubernetes), rather
    /// than a local one or a dormant session's local placeholder.
    #[cfg(feature = "plugins")]
    pub(crate) fn window_connection_is_live(&self, window_id: &fresh_core::WindowId) -> bool {
        self.windows
            .get(window_id)
            .is_some_and(|w| w.authority().session_spec().is_remote())
    }

    /// Adopt the now-active window's authority into the editor-wide caches,
    /// called by [`Self::set_active_window`] right after the active pointer
    /// moves. The per-window `resources.authority` is already correct (each
    /// window owns its own, re-pointed at creation / on
    /// `set_session_authority`); this propagates it to the single editor-wide
    /// `self.authority` the rest of the editor reads, and re-points quick-open
    /// at the new backend's filesystem/spawner.
    ///
    /// `previous_label` is the active backend's label *before* the switch:
    /// when it is unchanged (the overwhelmingly common local→local case, and
    /// any switch between same-backend windows) we skip the
    /// `authority_changed` hook + snapshot churn so window switching stays
    /// cheap and the status bar doesn't flicker.
    pub(crate) fn adopt_active_window_authority(&mut self, previous_label: &str) {
        // No editor-wide copy to update — the active backend *is*
        // `active_window().authority()`. Re-point quick-open at it and fire the
        // hook when the label actually changed.
        let (label_changed, fs, sp) = {
            let a = &self.active_window().authority();
            (
                a.display_label != previous_label,
                a.filesystem.clone(),
                a.process_spawner.clone(),
            )
        };
        self.quick_open_registry.set_file_backends(fs, sp);
        // Every switch of active window comes through here, so this is where
        // Quick Open picks up the incoming window's explorer visibility.
        self.sync_quick_open_file_visibility();
        if label_changed {
            #[cfg(feature = "plugins")]
            {
                self.update_plugin_state_snapshot();
                let label = self.active_window().authority().display_label.clone();
                self.plugin_manager.read().unwrap().run_hook(
                    "authority_changed",
                    crate::services::plugins::hooks::HookArgs::AuthorityChanged { label },
                );
            }
        }
    }

    /// Read-only access to the active authority.
    pub fn authority(&self) -> &crate::services::authority::Authority {
        // The editor's active backend *is* the active window's authority —
        // there is no separate editor-wide copy. Each window owns its
        // authority outright (no `Clone`), so a session's backend/trust/env
        // can never be shared into another window (issue #2280).
        self.active_window().authority()
    }

    /// Move the active window's connection out, leaving a local placeholder.
    pub fn take_active_authority(
        &mut self,
    ) -> std::sync::Arc<crate::services::authority::Connection> {
        let placeholder = self.open_connection(crate::services::authority::Connection::plain(
            crate::services::authority::Authority::local(
                std::sync::Arc::new(crate::services::workspace_trust::WorkspaceTrust::permissive()),
                std::sync::Arc::new(crate::services::env_provider::EnvProvider::inactive()),
            ),
        ));
        let taken = std::mem::replace(&mut self.active_window_mut().connection, placeholder);
        // The window lets its workspace go; the backend goes with it.
        self.release_connection(&taken).unwrap_or(taken)
    }

    /// Run a blocking effect (filesystem writes/deletes, teardown I/O) off
    /// the editor thread. This is the escape hatch for the "mutation now,
    /// effect off-loop" decomposition: the caller snapshots whatever the
    /// effect needs while still on the editor thread, then hands the I/O
    /// here. Fire-and-forget — effects that need a result should go through
    /// `plugin_offloop` and settle a callback instead.
    ///
    /// Falls back to running inline when the editor was constructed without
    /// a tokio runtime (some unit-test harnesses), preserving the old
    /// synchronous behaviour there.
    pub(crate) fn spawn_off_loop_effect(
        &self,
        label: &'static str,
        f: impl FnOnce() + Send + 'static,
    ) {
        match &self.tokio_runtime {
            Some(runtime) => {
                runtime.spawn_blocking(move || {
                    f();
                });
            }
            None => {
                tracing::debug!("spawn_off_loop_effect({label}): no runtime, running inline");
                f();
            }
        }
    }

    /// The editor's current working directory — the active window's project
    /// root. Derived, not stored: there is no separate `working_dir` field that
    /// could drift out of sync with the active window (issue #2056).
    /// Individual buffers may live elsewhere.
    pub fn working_dir(&self) -> &std::path::Path {
        &self.active_window().root
    }

    /// The directory context this editor was constructed against (config_dir,
    /// data_dir, …). Exposed so e2e tests can wire trust stores and other
    /// per-project state to the same locations the editor reads from.
    pub fn dir_context(&self) -> &crate::config_io::DirectoryContext {
        &self.dir_context
    }

    /// The currently active `Session`.
    ///
    /// Panics if the active session id is not present in the
    /// `sessions` map. That invariant is upheld by the constructor
    /// and `setActiveWindow` (when added) — if the panic ever fires
    /// it indicates a bug in session lifecycle code.
    pub fn active_window(&self) -> &crate::app::window::Window {
        self.windows
            .get(&self.active_window)
            .expect("active_window id must be a member of sessions")
    }

    pub(crate) fn file_explorer_slot_providers(
        &self,
    ) -> crate::view::file_tree::ExplorerSlotProviders {
        crate::view::file_tree::default_slot_providers()
    }

    pub(crate) fn file_explorer_slot_resolver(
        &self,
    ) -> crate::view::file_tree::ExplorerSlotResolver<'static> {
        self.file_explorer_slot_providers().resolver()
    }

    /// The active session's id.
    pub fn active_session_id(&self) -> fresh_core::WindowId {
        self.active_window.clone()
    }

    /// True iff the editor-global dock is open AND currently holds
    /// keyboard focus. Test helpers use this to wait for `Toggle Dock`'s
    /// async focus-grab to settle before dispatching subsequent keys;
    /// without that readiness check, keys can race into the editor
    /// during the gap and the test silently waits for a dock response
    /// that never comes.
    ///
    /// **Asked of the tree.** A focused dock keeps its keyboard layer under a
    /// centred panel, which holds the keyboard while it is up; whether the
    /// keys go to the dock is where the tree's focus is — inside the dock's
    /// interior (or its sink, for a dock with nothing described).
    pub fn is_dock_focused(&self) -> bool {
        use crate::view::shell::{panel, widgets::Slot};
        self.dock.as_ref().is_some_and(|d| d.focused)
            && self.shell_ui.as_ref().is_some_and(|ui| {
                [panel::interior_key(Slot::Dock), panel::sink_key(Slot::Dock)]
                    .iter()
                    .filter_map(|k| ui.find_by_key(k))
                    .any(|el| ui.has_focus_within(el))
            })
    }

    /// Allocate the next globally-unique `BufferId`. Use this in
    /// `impl Editor` handler bodies that mint new buffer ids. Handlers
    /// that have already moved to `impl Window` use
    /// `Window::alloc_buffer_id` (which delegates to the same
    /// `Arc<BufferIdAllocator>` shared via `WindowResources`).
    ///
    /// Keeps `next_buffer_id` in sync with the allocator's high-water
    /// mark so workspace snapshots that read the `next_buffer_id`
    /// counter directly continue to see a correct value. The
    /// allocator's atomic is the source of truth; this counter mirrors
    /// it for serialization compatibility.
    pub(crate) fn alloc_buffer_id(&mut self) -> fresh_core::BufferId {
        let id = self.buffer_id_alloc.next();
        // Bump the legacy counter past the freshly-issued id so
        // workspace serialization snapshots see a value at least one
        // greater than every issued id.
        if id.0 + 1 > self.next_buffer_id {
            self.next_buffer_id = id.0 + 1;
        }
        id
    }

    /// Number of sessions currently in the editor. Always 1 until
    /// the multi-session step lands.
    pub fn session_count(&self) -> usize {
        self.windows.len()
    }

    /// Look up a session by id. Returns `None` if `id` is not in
    /// the sessions map. Useful for tests; production code that
    /// needs the active session should use `active_window()`.
    pub fn session(&self, id: fresh_core::WindowId) -> Option<&crate::app::window::Window> {
        self.windows.get(&id)
    }

    /// `(id, label)` for every remote session discovered at boot but not yet
    /// connected — the authority-less `dormant_remote` descriptors that have no
    /// `Window` (so they don't show up in [`Self::session`]). Diagnostic / test
    /// accessor: a dive (`SetActiveWindow`) connects one and promotes it to a
    /// real window. See `bring_dormant_remote_online`.
    #[doc(hidden)]
    pub fn dormant_remote_sessions_for_test(&self) -> Vec<(fresh_core::WindowId, String)> {
        self.dormant_remote
            .iter()
            .map(|(id, d)| (id.clone(), d.label.clone()))
            .collect()
    }

    /// Active session's utility-dock panel-id → buffer-id map.
    /// Used by tests to assert that the active window's dock
    /// occupancy is what was set on it. (Pre-0b this asserted
    /// "warm-swap restored the stash"; post-0b every window owns
    /// its own dock, so the assertion is just "this window's
    /// `panel_ids` map matches expectations.")
    #[doc(hidden)]
    pub fn panel_ids_for_test(&self) -> &std::collections::HashMap<String, fresh_core::BufferId> {
        self.panel_ids()
    }

    /// Inject a panel_ids entry. Used by tests to populate the
    /// active session's dock occupancy without going through the
    /// async plugin command path.
    #[doc(hidden)]
    pub fn insert_panel_id_for_test(&mut self, key: String, buffer_id: fresh_core::BufferId) {
        self.panel_ids_mut().insert(key, buffer_id);
    }

    /// True iff the active session has an LSP manager attached. Every
    /// window now owns one by construction (`Window::new`), so this is
    /// always true; the helper is retained as a regression guard so a
    /// future change that reintroduces a manager-less window state is
    /// caught by the orchestrator-window tests.
    #[doc(hidden)]
    pub fn has_lsp_for_test(&self) -> bool {
        self.lsp().is_some()
    }

    /// `path_changed` events received so far. Test-only — used by
    /// `watch_path` e2e tests to assert kernel events surfaced to
    /// the editor.
    #[doc(hidden)]
    pub fn path_changes_for_test(&self) -> &[(u64, std::path::PathBuf, &'static str)] {
        &self.path_changes_for_test
    }

    /// Most-recent `WatchPathRegistered` plugin response, paired
    /// with its request_id. Test-only.
    #[doc(hidden)]
    pub fn last_watch_response_for_test(&self) -> Option<&(u64, Result<u64, String>)> {
        self.last_watch_response_for_test.as_ref()
    }

    /// Mutable access to the active session. Used by lifecycle code
    /// that re-targets per-session state (renaming, etc.). Same
    /// panic invariant as `active_window()`.
    pub fn active_window_mut(&mut self) -> &mut crate::app::window::Window {
        let id = self.active_window.clone();
        self.windows
            .get_mut(&id)
            .expect("active_window id must be a member of sessions")
    }

    /// Borrow one of the two coexisting widget-panel slots (centered
    /// modal vs. left dock). See `PanelSlot`.
    pub(crate) fn panel(
        &self,
        slot: crate::app::PanelSlot,
    ) -> Option<&crate::app::FloatingWidgetState> {
        match slot {
            crate::app::PanelSlot::Floating => self.floating_widget_panel.as_ref(),
            crate::app::PanelSlot::Dock => self.dock.as_ref(),
            crate::app::PanelSlot::Sidebar(i) => {
                self.sidebar_sections.get(i).and_then(|s| s.panel.as_ref())
            }
        }
    }

    /// Mutable handle to one of the two widget-panel slots.
    pub(crate) fn panel_mut(
        &mut self,
        slot: crate::app::PanelSlot,
    ) -> Option<&mut crate::app::FloatingWidgetState> {
        match slot {
            crate::app::PanelSlot::Floating => self.floating_widget_panel.as_mut(),
            crate::app::PanelSlot::Dock => self.dock.as_mut(),
            crate::app::PanelSlot::Sidebar(i) => self
                .sidebar_sections
                .get_mut(i)
                .and_then(|s| s.panel.as_mut()),
        }
    }

    /// Mutable handle to the slot *option* itself (for take/assign).
    ///
    /// `None` only for a sidebar index with no section — the two fixed
    /// slots always exist. Emptying a sidebar slot leaves its section as a
    /// header over a placeholder; dropping the section is
    /// `Editor::close_sidebar_section`.
    pub(crate) fn panel_opt_mut(
        &mut self,
        slot: crate::app::PanelSlot,
    ) -> Option<&mut Option<crate::app::FloatingWidgetState>> {
        match slot {
            crate::app::PanelSlot::Floating => Some(&mut self.floating_widget_panel),
            crate::app::PanelSlot::Dock => Some(&mut self.dock),
            crate::app::PanelSlot::Sidebar(i) => {
                self.sidebar_sections.get_mut(i).map(|s| &mut s.panel)
            }
        }
    }

    /// Which slot currently holds the panel with this identity, if any.
    ///
    /// **Not `plugins`-gated, though its first caller was.** The panel slots
    /// and `PanelKey` are ungated, and S6 gave this a second caller in
    /// `advance_panel_focus_in_tree`, which the focus ring reaches on every
    /// host-driven advance whether or not plugins are compiled in. The gate was
    /// inherited from the one caller it used to have, and `--no-default-features
    /// --features runtime` is where that showed.
    pub(crate) fn slot_of_panel(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<crate::app::PanelSlot> {
        if self
            .floating_widget_panel
            .as_ref()
            .is_some_and(|f| &f.panel_key == panel_key)
        {
            Some(crate::app::PanelSlot::Floating)
        } else if self
            .dock
            .as_ref()
            .is_some_and(|f| &f.panel_key == panel_key)
        {
            Some(crate::app::PanelSlot::Dock)
        } else {
            self.sidebar_sections
                .iter()
                .position(|s| s.panel.as_ref().is_some_and(|f| &f.panel_key == panel_key))
                .map(crate::app::PanelSlot::Sidebar)
        }
    }

    /// The active window's layout-cache (split-leaf rects, tab rects,
    /// file-explorer rect, view-line mappings). Mouse hit-testing and
    /// visual-line motion read from here.
    /// What the pointer is on.
    ///
    /// One answer, from one walk. There were two: the tree wrote `shell_hover`
    /// and a box walk wrote `mouse_state.hover_target`, and because the walk
    /// ran *after* the tree on the same event it could erase a migrated
    /// surface's hover — which is what happened to the split dividers when
    /// they became nodes, the walk finding nothing under that cell and storing
    /// `None` over the tree's answer. The walk is gone; the field it wrote is
    /// gone with it.
    pub fn hovered(&self) -> Option<crate::app::types::HoverTarget> {
        self.shell_hover.clone()
    }

    /// The active window's editor-chrome layout cache (status bar,
    /// menu, popups, prompt overlay, full-frame cell-theme map).
    /// Mouse hit-testing reads from here.
    pub(crate) fn active_chrome(&self) -> &crate::app::types::ChromeLayout {
        &self.active_window().chrome_layout
    }

    /// Mutable handle to the active window's chrome-layout cache.
    /// Renderer writes status-bar / menu / popup / prompt-overlay
    /// hit-test rects here at the end of each frame.
    pub(crate) fn active_chrome_mut(&mut self) -> &mut crate::app::types::ChromeLayout {
        &mut self.active_window_mut().chrome_layout
    }

    /// Active window's utility-dock panel-id → buffer-id map.
    /// Each window owns its own dock; switching windows shows a
    /// different (possibly empty) dock.
    pub(crate) fn panel_ids(&self) -> &std::collections::HashMap<String, BufferId> {
        &self.active_window().panel_ids
    }

    /// Mutable handle to the active window's panel-id map.
    pub(crate) fn panel_ids_mut(&mut self) -> &mut std::collections::HashMap<String, BufferId> {
        &mut self.active_window_mut().panel_ids
    }

    /// Active window's file-explorer view (`None` if it's never been
    /// opened in this window). Each window has its own tree;
    /// switching windows shows that window's view (or none).
    pub fn file_explorer(&self) -> Option<&FileTreeView> {
        self.active_window().file_explorer.as_ref()
    }

    /// Mutable handle to the active window's file-explorer view.
    /// Holds `&mut self` for the call's lifetime — for sites that
    /// also need to read other Editor fields, use direct
    /// `self.windows.get_mut(&self.active_window).and_then(|w| w.file_explorer.as_mut())`
    /// instead so the borrow on `self.windows` stays disjoint.
    pub fn file_explorer_mut(&mut self) -> Option<&mut FileTreeView> {
        self.active_window_mut().file_explorer.as_mut()
    }

    /// Active window's buffer storage. Each window owns its
    /// `EditorState` map outright; closing the window drops them.
    /// Cross-window iteration goes through `self.windows.values()`
    /// directly.
    pub(crate) fn buffers(&self) -> &crate::app::window::WindowBuffers {
        &self.active_window().buffers
    }

    /// Every open window's id, ascending. `windows` is a `HashMap`, so
    /// shutdown work that touches every workspace needs an order of its own to
    /// be reproducible.
    pub fn window_ids_sorted(&self) -> Vec<fresh_core::WindowId> {
        let mut ids: Vec<_> = self.windows.keys().cloned().collect();
        ids.sort();
        ids
    }

    /// Run `f` with the active-window pointer temporarily retargeted.
    ///
    /// Lets work that spans every workspace (shutdown; reloading a file
    /// restored behind its buffers' back) reuse the many per-window helpers
    /// written against `active_window` instead of growing a
    /// window-parameterized twin of each (issue #3189). Deliberately not
    /// [`Editor::set_active_window`]: no checkpoint, materialization, hooks
    /// or layout — none of which such work wants.
    ///
    /// Only safe for synchronous, non-rendering work: nothing here may yield
    /// to the event loop or paint, or the user sees the wrong workspace. A
    /// panic in `f` leaves the pointer retargeted, tolerable only because a
    /// panic ends the editor anyway.
    pub(crate) fn with_window_retargeted<R>(
        &mut self,
        window_id: fresh_core::WindowId,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        if !self.windows.contains_key(&window_id) {
            tracing::warn!("with_window_retargeted: unknown window id {window_id}");
            return f(self);
        }
        let previous = self.active_window.clone();
        self.active_window = window_id;
        let out = f(self);
        self.active_window = previous;
        out
    }

    /// Mutable handle to the active window's buffer storage.
    /// Holds `&mut self` for the call's lifetime — at sites that
    /// need a concurrent mutable borrow on another Window field
    /// (`splits`, `event_logs`, etc.) take a single
    /// `let window = self.windows.get_mut(&self.active_window).unwrap()`
    /// and split-access the disjoint sub-fields directly.
    pub(crate) fn buffers_mut(&mut self) -> &mut crate::app::window::WindowBuffers {
        &mut self.active_window_mut().buffers
    }

    /// Active window's LSP manager. Each window owns one rooted at its
    /// project root (built in `Window::new`), so this is always
    /// present; the `Option` is retained for call-site ergonomics and
    /// because the active-window lookup is itself fallible in spirit.
    pub(crate) fn lsp(&self) -> Option<&crate::services::lsp::manager::LspManager> {
        Some(&self.active_window().lsp)
    }

    /// Mutable handle to the active window's LSP manager. Same
    /// borrow caveat as `file_explorer_mut()`: at sites that also
    /// need to read other Editor fields, prefer direct
    /// `self.windows.get_mut(&self.active_window).map(|w| &mut w.lsp)`.
    pub(crate) fn lsp_mut(&mut self) -> Option<&mut crate::services::lsp::manager::LspManager> {
        Some(&mut self.active_window_mut().lsp)
    }

    /// Return buffer ids whose on-disk path sits at or under `root`.
    /// Used by file-explorer operations that need to react when a file
    /// or directory on disk goes away or moves.
    pub fn buffer_ids_under_path(&self, root: &std::path::Path) -> Vec<BufferId> {
        self.windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .iter()
            .filter_map(|(id, state)| {
                let p = state.buffer.file_path()?;
                if p == root || p.starts_with(root) {
                    Some(*id)
                } else {
                    None
                }
            })
            .collect()
    }

    /// Get remote connection info if editing remote files
    ///
    /// Returns `Some("user@host")` for remote editing, `None` for local.
    pub fn remote_connection_info(&self) -> Option<&str> {
        self.authority().filesystem.remote_connection_info()
    }

    /// Get connection string for display in status bar and file explorer.
    ///
    /// Per principle 9, identity lives in the authority. The label set
    /// by whoever constructed the authority wins; if it is empty (the
    /// SSH constructor leaves it that way) we fall back to the
    /// filesystem's `remote_connection_info()`, which knows how to
    /// annotate disconnected SSH sessions.
    pub fn connection_display_string(&self) -> Option<String> {
        if !self.authority().display_label.is_empty() {
            return Some(self.authority().display_label.clone());
        }
        self.remote_connection_info().map(|conn| {
            if self.authority().filesystem.is_remote_connected() {
                conn.to_string()
            } else {
                format!("{} (Disconnected)", conn)
            }
        })
    }

    /// Open the status log file (user clicked on status message)
    pub fn open_status_log(&mut self) {
        if let Some(path) = self.status_log_path.clone() {
            // Use open_local_file since log files are always local
            match self.active_window_mut().open_local_file(&path) {
                Ok(buffer_id) => {
                    self.active_window_mut()
                        .mark_buffer_read_only(buffer_id, true);
                }
                Err(e) => {
                    tracing::error!("Failed to open status log: {}", e);
                }
            }
        } else {
            self.set_status_message("Status log not available".to_string());
        }
    }

    /// Current phase of an interactive in-editor self-update (drives the
    /// status-bar update indicator).
    pub fn self_update_phase(&self) -> crate::services::release_checker::SelfUpdatePhase {
        self.self_update_phase
    }

    /// Mark that an interactive self-update has started in a local terminal
    /// buffer, remembering the terminal (to match its `TerminalExited`) and the
    /// (window, buffer) so the indicator can switch back to it.
    pub fn begin_self_update(
        &mut self,
        terminal: fresh_core::TerminalId,
        window: fresh_core::WindowId,
        buffer: fresh_core::BufferId,
    ) {
        self.self_update_phase = crate::services::release_checker::SelfUpdatePhase::Running;
        self.self_update_terminal = Some(terminal);
        self.self_update_output = Some((window, buffer));
    }

    /// Move the update indicator to its terminal state when the update terminal
    /// exits. The child's exit code carries which of the three outcomes it was
    /// — see [`SelfUpdatePhase::from_exit_code`].
    ///
    /// [`SelfUpdatePhase::from_exit_code`]:
    ///     crate::services::release_checker::SelfUpdatePhase::from_exit_code
    pub fn finish_self_update(&mut self, exit_code: Option<i32>) {
        use crate::services::release_checker::SelfUpdatePhase;
        self.self_update_phase = SelfUpdatePhase::from_exit_code(exit_code);
    }

    /// Switch to the update terminal buffer so the user can watch progress or
    /// read the outcome. The update always runs locally, so this is a local
    /// terminal buffer regardless of any remote authority attached to the
    /// window. If the buffer has since been closed, report that instead.
    pub fn show_self_update_output(&mut self) {
        if let Some((window, buffer)) = self.self_update_output.clone() {
            let exists = self
                .windows
                .get(&window)
                .is_some_and(|w| w.buffers.get(&buffer).is_some());
            if exists {
                self.active_window = window;
                self.sync_quick_open_file_visibility();
                self.active_window_mut().set_active_buffer(buffer);
                return;
            }
        }
        self.set_status_message(t!("update.log_unavailable").to_string());
    }

    /// Check for and handle any new warnings in the warning log
    ///
    /// Updates the general warning domain for the status bar.
    /// Returns true if new warnings were found.
    pub fn check_warning_log(&mut self) -> bool {
        let path = match &self.warning_log {
            Some((receiver, path)) => {
                let mut new_warning_count = 0usize;
                while receiver.try_recv().is_ok() {
                    new_warning_count += 1;
                }
                if new_warning_count == 0 {
                    return false;
                }
                (path.clone(), new_warning_count)
            }
            None => return false,
        };
        let (path, new_warning_count) = path;
        self.active_window_mut()
            .warning_domains
            .general
            .add_warnings(new_warning_count);
        self.active_window_mut()
            .warning_domains
            .general
            .set_log_path(path);

        true
    }

    // Get the warning domain registry.
    // Warning-domain accessors live on `impl Window`:
    //  - `clear_warnings` — call as `self.active_window_mut().clear_warnings()`.
    //  - Read access via `active_window().warning_domains` directly
    //    (and its `.general` / `.lsp` sub-registries).
    // `has_lsp_error`, `get_effective_warning_level`,
    // `get_general_warning_level`, `get_general_warning_count`,
    // `get_warning_domains`, `get_warning_log_path`,
    // `clear_warning_indicator` were thin getters with no remaining
    // callers and have been removed.

    /// Open the warning log file (user-initiated action). Stays on
    /// `impl Editor` because it calls editor-orchestration helpers
    /// (`open_local_file`, `mark_buffer_read_only`).
    pub fn open_warning_log(&mut self) {
        if let Some(path) = self
            .active_window_mut()
            .warning_domains
            .general
            .log_path
            .clone()
        {
            // Use open_local_file since log files are always local
            match self.active_window_mut().open_local_file(&path) {
                Ok(buffer_id) => {
                    self.active_window_mut()
                        .mark_buffer_read_only(buffer_id, true);
                }
                Err(e) => {
                    tracing::error!("Failed to open warning log: {}", e);
                }
            }
        }
    }

    // `update_lsp_warning_domain` lives on `impl Window` — call it via
    // `self.active_window_mut().update_lsp_warning_domain()`.

    /// Check if mouse hover timer has expired and trigger LSP hover request
    ///
    /// This implements debounced hover - we wait for the configured delay before
    /// sending the request to avoid spamming the LSP server on every mouse move.
    /// Returns true if a hover request was triggered.
    /// True when the LSP status popup (the one opened by clicking the "LSP"
    /// indicator in the status bar) is the top popup.
    ///
    /// Hover popups share the active state's popup stack with it, but the LSP
    /// status popup is non-transient, so the hover dismiss-transients pass
    /// leaves it in place and a hover would stack on top of it. Callers use
    /// this to suppress hover while it is open.
    pub(crate) fn is_lsp_status_popup_open(&self) -> bool {
        self.active_state()
            .popups
            .top()
            .is_some_and(|p| matches!(p.resolver, crate::view::popup::PopupResolver::LspStatus))
    }

    pub fn check_mouse_hover_timer(&mut self) -> bool {
        // Check if mouse hover is enabled
        if !self.config.editor.mouse_hover_enabled {
            return false;
        }

        // Nothing armed: skip the overlay checks below, which run every tick.
        if self.active_window().mouse_state.lsp_hover_state.is_none() {
            return false;
        }

        // Suppress hover while the LSP status popup is open so the hover card
        // doesn't stack on top of it.
        if self.is_lsp_status_popup_open() {
            return false;
        }

        // Suppress hover while a modal overlay (Open File dialog, command
        // palette, menu, …) covers the editor: the tracked position maps to
        // the buffer behind the overlay, and the resulting popup would render
        // on top of the dialog (sinelaw/fresh#2912). This also covers a hover
        // armed just before the modal opened — the pending timer must not
        // fire underneath it.
        if self.modal_overlay_active() {
            return false;
        }

        let hover_delay = std::time::Duration::from_millis(self.config.editor.mouse_hover_delay_ms);

        // Get hover state without borrowing self
        let hover_info = match self.active_window_mut().mouse_state.lsp_hover_state {
            Some((byte_pos, start_time, screen_x, screen_y, buffer_id)) => {
                if self.active_window_mut().mouse_state.lsp_hover_request_sent {
                    return false; // Already sent request for this position
                }
                if start_time.elapsed() < hover_delay {
                    return false; // Timer hasn't expired yet
                }
                Some((byte_pos, screen_x, screen_y, buffer_id))
            }
            None => return false,
        };

        let Some((byte_pos, screen_x, screen_y, buffer_id)) = hover_info else {
            return false;
        };

        // Request hover at the byte position — only mark as sent if dispatched
        match self.request_hover_at_position(byte_pos, buffer_id, (screen_x, screen_y)) {
            Ok(true) => {
                self.active_window_mut().mouse_state.lsp_hover_request_sent = true;
                true
            }
            Ok(false) => false, // no server ready, timer will retry
            Err(e) => {
                tracing::debug!("Failed to request hover: {}", e);
                false
            }
        }
    }

    // `check_semantic_highlight_timer` lives on `impl Window` — call it
    // via `self.active_window().check_semantic_highlight_timer()`.

    // `check_diagnostic_pull_timer` lives on `impl Window` — call it via
    // `self.active_window_mut().check_diagnostic_pull_timer()`. Pulls
    // run against the active window's LSP manager and its per-window
    // `scheduled_diagnostic_pull` debounce slot.

    /// Check if completion trigger timer has expired and trigger completion if so
    ///
    /// This implements debounced completion - we wait for quick_suggestions_delay_ms
    /// before sending the completion request to avoid spamming the LSP server.
    /// Returns true if a completion request was triggered.
    pub fn check_completion_trigger_timer(&mut self) -> bool {
        // Check if we have a scheduled completion trigger
        let Some(trigger_time) = self.active_window_mut().scheduled_completion_trigger else {
            return false;
        };

        // Check if the timer has expired
        if Instant::now() < trigger_time {
            return false;
        }

        // Clear the scheduled trigger
        self.active_window_mut().scheduled_completion_trigger = None;

        // Don't trigger if a popup is already visible
        if self.active_state().popups.is_visible() {
            return false;
        }

        // Trigger the completion request(s)
        if self.config.editor.completion_popup_auto_show {
            self.request_completion();
        }
        if self.config.editor.enable_ghost_text {
            if let Err(err) = self.request_inline_completion_automatic() {
                tracing::debug!("Failed to request inline completion: {err}");
            }
        }

        self.config.editor.completion_popup_auto_show || self.config.editor.enable_ghost_text
    }
}
