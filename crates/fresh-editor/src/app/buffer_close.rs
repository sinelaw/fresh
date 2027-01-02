//! Buffer-close and tab-management orchestrators on `Editor`.
//!
//! Closing a buffer in this editor is non-trivial: it involves removing
//! the buffer from the registry, cleaning up LSP state and semantic
//! tokens, deciding what to focus next via the focus-history LRU,
//! adjusting split tab lists, and (for terminal buffers) tearing down
//! the terminal manager. The whole cluster lives here.
//!
//! Also includes tab navigation (next/prev/cycle, navigate_back/forward,
//! switch_buffer) which depends on the same focus-history machinery.

use fresh_editor_core::model::host_path::AsHostPath;
use fresh_i18n::t;

use crate::model::event::{BufferId, Event, LeafId};
use crate::view::prompt::PromptType;

use super::Editor;

/// Which buffer a split should show after the one being closed is removed,
/// chosen by [`Editor::resolve_close_replacement`].
struct CloseReplacement {
    /// Buffer the host split's `active_buffer` becomes.
    buffer: BufferId,
    /// `true` when no other buffer existed and a fresh empty one was created.
    created_empty: bool,
    /// Set when the LRU landing target was a buffer *group* rather than a
    /// buffer: `buffer` is then only housekeeping and the caller re-activates
    /// the group tab on this leaf.
    return_to_group: Option<LeafId>,
}

/// Who closed a buffer, which decides whether Recent Files offers it
/// again: a tab the user closed is; a buffer the editor closed on its own —
/// a replaced or dismissed preview, a duplicate dropped because another
/// workspace has the file, the buffer of a file the user deleted — is not.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CloseCause {
    User,
    Editor,
}

impl Editor {
    /// Close the given buffer
    pub fn close_buffer(&mut self, id: BufferId) -> anyhow::Result<()> {
        self.close_buffer_by(id, CloseCause::User)
    }

    /// [`Self::close_buffer`], naming who closed it.
    pub(crate) fn close_buffer_by(
        &mut self,
        id: BufferId,
        cause: CloseCause,
    ) -> anyhow::Result<()> {
        // Check for unsaved changes
        if let Some(state) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&id)
        {
            if state.buffer.is_modified() {
                return Err(anyhow::anyhow!("Buffer has unsaved changes"));
            }
        }
        self.close_buffer_internal(id, false, cause)
    }

    /// Force close the given buffer without checking for unsaved changes
    /// Use this when the user has already confirmed they want to discard changes
    pub fn force_close_buffer(&mut self, id: BufferId) -> anyhow::Result<()> {
        self.force_close_buffer_by(id, CloseCause::User)
    }

    /// [`Self::force_close_buffer`], naming who closed it.
    pub(crate) fn force_close_buffer_by(
        &mut self,
        id: BufferId,
        cause: CloseCause,
    ) -> anyhow::Result<()> {
        self.close_buffer_internal(id, false, cause)
    }

    /// Close the last editor tab while a Utility Dock is present, keeping the
    /// editor leaf alive but empty (issue #2283). The editor leaf we intend to
    /// keep is made the active split so the synthesized placeholder buffer
    /// lands there rather than in the dock, then the closing buffer is torn
    /// down with `force_empty_placeholder` so no dock terminal gets adopted.
    pub(crate) fn close_tab_keeping_editor_leaf_empty(
        &mut self,
        id: BufferId,
        split_id: LeafId,
    ) -> anyhow::Result<()> {
        self.active_window_mut()
            .split_manager_mut()
            .set_active_split(split_id);
        self.close_buffer_internal(id, true, CloseCause::User)
    }

    /// Close `buffer_id` once the user has confirmed closing its last tab
    /// (Discard, or Save once the file is written). When that tab is the
    /// only one of its split and another editor split exists, the split
    /// closes first, as when closing an unmodified buffer's last tab in
    /// [`Editor::close_tab_in_split`]; without that, the emptied pane would
    /// be refilled with some unrelated buffer.
    pub(crate) fn close_confirmed_buffer(&mut self, id: BufferId) -> anyhow::Result<()> {
        let hosts: Vec<LeafId> = self
            .active_window()
            .split_view_states()
            .iter()
            .filter(|(&split_id, view_state)| {
                view_state.has_buffer(id) && !self.active_window().is_borrowing_panel(split_id, id)
            })
            .map(|(&split_id, _)| split_id)
            .collect();
        // A buffer that is still a tab of another split keeps its view
        // there; no split closes. A buffer-group panel that borrows the
        // buffer is no tab of it (it closes with the buffer), so it does not
        // count, as in `close_tab_in_split`.
        let collapsed = match hosts[..] {
            [split_id] => self.close_split_if_sole_tab(split_id, id),
            _ => false,
        };
        let closed = self.force_close_buffer(id);
        if collapsed {
            // Focus moved to the surviving split; restore terminal mode for
            // its buffer after the close, as `close_tab_in_split` does
            // (issue #2485).
            self.sync_terminal_mode_to_active_buffer();
        }
        closed
    }

    /// How many of `split_id`'s tabs survive closing `closing`: every tab
    /// but the buffer's own and those of the groups showing it in a panel,
    /// which close with it (`close_groups_borrowing`). A group tab counts
    /// otherwise: a pane holding the tab of a group that does not show the
    /// buffer is not left empty by the close, and closing the pane would
    /// close that group with it (issue #3688).
    fn tabs_left_after_closing(&self, split_id: LeafId, closing: BufferId) -> usize {
        use crate::view::split::TabTarget;
        let window = self.active_window();
        let Some(vs) = window.split_view_states().get(&split_id) else {
            return 0;
        };
        vs.open_buffers
            .iter()
            .filter(|t| match t {
                TabTarget::Buffer(b) => *b != closing,
                TabTarget::Group(leaf) => !window.buffer_groups.values().any(|g| {
                    g.representative_split == Some(*leaf) && g.borrowed_buffers.contains(&closing)
                }),
            })
            .count()
    }

    /// Close `split_id` when it holds no tab that outlives closing `closing` and another
    /// EDITOR split exists to take its space. Returns whether it closed.
    ///
    /// The Utility Dock is a role-tagged leaf, NOT an editor split, so it
    /// must be excluded from this count (issue #2283). Counting it took the
    /// "close the whole split" path when the sole editor tab was closed,
    /// collapsing the editor leaf and promoting the dock's terminals into
    /// the main tab bar.
    fn close_split_if_sole_tab(&mut self, split_id: LeafId, closing: BufferId) -> bool {
        let sole_tab = self.tabs_left_after_closing(split_id, closing) == 0;
        let has_other_editor_splits = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.splits())
            .map(|(mgr, _)| {
                use crate::view::split::SplitRole;
                mgr.root().leaf_split_ids().iter().any(|&lid| {
                    lid != split_id && mgr.leaf_role(lid) != Some(SplitRole::UtilityDock)
                })
            })
            .expect("active window must have a populated split layout");
        if !(sole_tab && has_other_editor_splits) {
            return false;
        }
        self.handle_close_split(split_id.into());
        true
    }

    /// Internal helper to close a buffer (shared by close_buffer and force_close_buffer)
    fn close_buffer_internal(
        &mut self,
        id: BufferId,
        force_empty_placeholder: bool,
        cause: CloseCause,
    ) -> anyhow::Result<()> {
        // Discard any async pastes whose anchors live in this buffer:
        // when the result arrives the buffer state will be gone, and
        // there's no useful place to land the text without it. Done
        // first so the rest of close doesn't observe a transient
        // pending entry that points at a half-torn-down buffer.
        self.cancel_pending_pastes_for_buffer(id);

        // Whether a workspace server keeps this buffer's document in step
        // has to be read before the document is released below, which is
        // what makes it stop being one of that server's (#3970).
        let workspace_synced = self.active_window().lsp_synced_by_server(id);

        // A workspace server's document: release it there.
        self.active_window_mut().leave_shared_doc(id);

        // A group showing this buffer in a panel it borrowed closes first, so
        // no panel is left on a buffer that is gone.
        self.close_groups_borrowing(id);

        // Remember the file for Recent Files. Before preview tracking is
        // cleared below: a preview tab the user closes is not recorded.
        if cause == CloseCause::User {
            self.record_closed_file(id);
        }

        // Clear preview tracking if we're closing the current preview buffer.
        // This keeps `preview` from pointing at a freed buffer id.
        if let Some((_, preview_id)) = self.active_window().preview {
            if preview_id == id {
                self.active_window_mut().preview = None;
            }
        }

        // Complete any --wait tracking for this buffer
        if let Some((wait_id, _)) = self.active_window_mut().wait_tracking.remove(&id) {
            self.active_window_mut().completed_waits.push(wait_id);
        }

        // Save file state before closing (for per-file session persistence).
        // Snapshot on this thread, write on the runtime: the state file write
        // (canonicalize + create_dir_all + temp file + rename) is disk I/O
        // that has no business inside a close that may run mid-frame.
        if let Some((path, file_state)) = self.active_window().file_state_on_close_snapshot(id) {
            let machine = self.active_window().machine();
            let ephemeral = self.config().editor.ephemeral_file_patterns.clone();
            self.spawn_off_loop_effect("file_state_on_close", move || {
                crate::workspace::PersistedFileWorkspace::save(
                    &machine, &path, file_state, &ephemeral,
                );
                tracing::debug!("Saved file state on close for {:?}", path);
            });
        }

        // Delete recovery data for explicitly closed buffers (including unnamed)
        if let Err(e) = self.delete_buffer_recovery(id) {
            tracing::debug!("Failed to delete buffer recovery on close: {}", e);
        }

        self.active_window_mut()
            .notify_lsp_buffer_closed(id, workspace_synced);

        // If closing a terminal buffer, tear down its terminal-side state.
        // Removing the entry drops the buffer's remembered mode with it.
        if let Some(tb) = self.active_window_mut().terminal_buffers.remove(&id) {
            self.cleanup_closed_terminal(id, tb.terminal_id);
        }
        // An exited terminal has nothing left to restart once its tab is gone.
        self.active_window_mut().exited_terminals.remove(&id);

        // Capture before resolving the replacement: the last-resort
        // `new_buffer()` path calls `set_active_buffer`, which would change
        // `active_buffer()` out from under this check.
        let closing_active = self.active_buffer() == id;

        // The split the replacement lands in.
        let active_split = self.active_window().split_manager().active_split();

        let CloseReplacement {
            buffer: replacement_buffer,
            created_empty: created_empty_buffer,
            return_to_group,
        } = self.resolve_close_replacement(id, active_split, force_empty_placeholder);

        // Switch to replacement buffer BEFORE updating splits.
        // Only needed when the closing buffer is the one the user is
        // looking at — otherwise the current active buffer stays.
        if closing_active {
            // Whether the replacement already has a tab in the host split,
            // read before `set_active_buffer` gives it one.
            let was_tab = self
                .active_window()
                .split_view_states()
                .get(&active_split)
                .is_some_and(|vs| vs.has_buffer(replacement_buffer));

            self.set_active_buffer(replacement_buffer);

            // If we landed on a buffer that had no tab here to fill the
            // Group-case housekeeping slot, scrub the *visible* side effects
            // (`open_buffers`, `focus_history`) so it doesn't appear as a
            // tab. That is a hidden panel buffer, or a file a group panel
            // borrowed without a tab of its own — the files of a
            // `--diff` comparison (issue #3688). The view state
            // `set_buffer_tab` inserted has to stay — the buffer tab always
            // has one — but it's harmless as long as
            // the plugin-snapshot lookup skips it; see
            // `snapshot_source_split` in `update_plugin_state_snapshot`.
            let hidden = self
                .active_window()
                .buffer_metadata
                .get(&replacement_buffer)
                .is_some_and(|m| m.hidden_from_tabs);
            if return_to_group.is_some() && (hidden || !was_tab) {
                use crate::view::split::TabTarget;
                if let Some(vs) = self
                    .active_window_mut()
                    .split_view_states_mut()
                    .get_mut(&active_split)
                {
                    vs.open_buffers
                        .retain(|t| *t != TabTarget::Buffer(replacement_buffer));
                    vs.focus_history
                        .retain(|t| *t != TabTarget::Buffer(replacement_buffer));
                }
            }
        }

        // Update all splits that are showing this buffer to show the replacement.
        // Routed through `set_pane_buffer` so the split tree and the
        // matching `SplitViewState` stay consistent — updating only the
        // tree left SVS pointing at the buffer we were about to free,
        // which caused the click panic in issue #1620.
        let splits_to_update = self.active_window().split_manager().splits_for_buffer(id);
        for split_id in splits_to_update {
            self.active_window_mut()
                .set_pane_buffer(split_id, replacement_buffer);
        }

        self.purge_buffer_state(id);

        if closing_active {
            if created_empty_buffer && self.config.file_explorer.auto_open_on_last_buffer_close {
                self.focus_file_explorer();
            }
            if let Some(group_leaf) = return_to_group {
                self.activate_group_tab(active_split, group_leaf);
            }
        }

        // Drop any diff baselines registered against this buffer; their
        // lifecycle follows the buffer's, like composite source panes.
        #[cfg(feature = "plugins")]
        self.diff_baselines.drop_for_buffer(id);

        // Notify plugins so they can reset any state tied to this buffer
        // (e.g. a plugin that owns a buffer group clears its `isOpen` flag
        // when the group is closed via the tab's close button rather than
        // through the plugin's own close command).
        self.plugin_manager.read().unwrap().run_hook(
            "buffer_closed",
            fresh_core::hooks::HookArgs::BufferClosed {
                buffer_id: id,
                window_id: self.active_window.clone(),
            },
        );
        // The sidebar sections scoped to this buffer go with it.
        self.drop_sidebar_sections_for_buffer(id);

        // Its file lock, if no other buffer here holds the file: an editor
        // waiting on the file gets it now
        self.sync_file_locks();

        Ok(())
    }

    /// Tear down the terminal-side state for a closing terminal buffer:
    /// stop the process, drop its title / foreground-name caches, retain the
    /// searchable backing log while removing the raw one, and leave terminal
    /// mode if this was the focused terminal.
    fn cleanup_closed_terminal(
        &mut self,
        id: BufferId,
        terminal_id: crate::services::terminal::TerminalId,
    ) {
        // Leave its backing file as a checkpoint would, the screen after the
        // scrollback with no tail left in between, before it is kept below
        // for search: a tail with lines streamed past it would otherwise
        // stay in the kept file, those lines in it twice.
        if let (Some(path), Some(handle)) = (
            self.active_window()
                .terminal_backing_files
                .get(&terminal_id)
                .cloned(),
            self.active_window().terminal_manager.get(terminal_id),
        ) {
            if let Ok(mut state) = handle.state.lock() {
                let fs = crate::app::terminal::terminal_backing_fs();
                let mut file = crate::services::terminal::BackingFileAt {
                    fs: fs.as_ref(),
                    path: &path,
                };
                if let Err(e) = state.write_backing_file_tail(&mut file) {
                    tracing::warn!("Failed to sync closing terminal's backing file: {}", e);
                }
            }
        }

        // Close the terminal process
        self.active_window_mut().terminal_manager.close(terminal_id);
        // Drop any explicit-title marker / cached foreground name so the
        // id can't carry stale auto-naming state if a future buffer
        // reuses it.
        self.active_window_mut()
            .terminal_explicit_titles
            .remove(&id);
        self.active_window_mut().local_terminals.remove(&id);
        self.active_window_mut().terminal_fg_cache.remove(&id);

        // Retain the rendered backing file so its scrollback stays
        // searchable after close (Universal Search "Terminals" scope).
        // Rename rather than leave in place: backing files are named
        // by terminal id, which restarts per session, so a future
        // same-id terminal would otherwise clobber this log.
        //
        // The rename, the raw-log delete, and above all the retained-file
        // GC (a directory scan plus up to hundreds of deletes) are disk
        // I/O — run on the runtime, not inside a close that may run
        // mid-frame. Only the map removals need this thread.
        let backing_file = self
            .active_window_mut()
            .terminal_backing_files
            .remove(&terminal_id);
        let log_file = self
            .active_window_mut()
            .terminal_log_files
            .remove(&terminal_id);
        if backing_file.is_some() || log_file.is_some() {
            let backing = backing_file.clone();
            self.spawn_off_loop_effect("terminal_backing_cleanup", move || {
                if let Some(ref path) = backing {
                    Self::retain_closed_terminal_backing(path);
                }
                if let Some(log_file) = log_file {
                    if backing.as_ref() != Some(&log_file) {
                        // Best-effort cleanup of temporary terminal files.
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = crate::app::terminal::terminal_backing_fs()
                            .remove_file(log_file.as_host());
                    }
                }
            });
        }

        // The buffer's remembered mode was dropped when its `terminal_buffers`
        // entry was removed by the caller — nothing else to clean up here.

        // Leave the Terminal key context if we were in it (the terminal buffer
        // and its per-split scrollback set are gone; nothing left to be live).
        if self.active_window().key_context == crate::input::keybindings::KeyContext::Terminal {
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        }
    }

    /// Choose which buffer the host split should show after `id` is closed.
    ///
    /// Walks `active_split`'s focus-history LRU (most recent first) for a
    /// still-valid buffer or group tab, then falls back to any visible
    /// buffer, then any buffer at all, and finally synthesizes a fresh
    /// `[No Name]` buffer — the editor must always hold at least one. This
    /// naturally handles both buffer and group tabs: whichever the user was
    /// looking at most recently wins.
    fn resolve_close_replacement(
        &mut self,
        id: BufferId,
        active_split: LeafId,
        force_empty_placeholder: bool,
    ) -> CloseReplacement {
        // Forced empty state (issue #2283): the caller closed the last editor
        // tab while a Utility Dock is present and wants the editor leaf kept
        // alive but blank — NOT re-populated with an arbitrary remaining
        // buffer. Crucially, the normal fallbacks below would happily adopt a
        // dock TERMINAL buffer (terminals aren't `hidden_from_tabs`), ejecting
        // it into the editor. So synthesize a placeholder unconditionally and
        // short-circuit before any buffer-adoption logic runs.
        if force_empty_placeholder {
            let new_id = self.new_buffer();
            if let Some(meta) = self.active_window_mut().buffer_metadata.get_mut(&new_id) {
                meta.hidden_from_tabs = true;
                meta.synthetic_placeholder = true;
            }
            return CloseReplacement {
                buffer: new_id,
                created_empty: true,
                return_to_group: None,
            };
        }

        let replacement_target: Option<crate::view::split::TabTarget> = self
            .active_window()
            .split_view_states()
            .get(&active_split)
            .and_then(|vs| {
                use crate::view::split::TabTarget;
                vs.focus_history.iter().rev().find_map(|t| match t {
                    TabTarget::Buffer(bid) if *bid == id => None, // skip the closing buffer
                    TabTarget::Buffer(bid) => {
                        // Skip hidden-from-tabs buffers (panel helpers etc.)
                        let hidden = self
                            .active_window()
                            .buffer_metadata
                            .get(bid)
                            .map(|m| m.hidden_from_tabs)
                            .unwrap_or(false);
                        if hidden
                            || !self
                                .windows
                                .get(&self.active_window)
                                .map(|w| &w.buffers)
                                .expect("active window present")
                                .contains_key(bid)
                        {
                            None
                        } else {
                            Some(*t)
                        }
                    }
                    TabTarget::Group(leaf) => {
                        // Only if the group still exists
                        if self.active_window().grouped_subtrees.contains_key(leaf) {
                            Some(*t)
                        } else {
                            None
                        }
                    }
                })
            });

        // Any visible buffer other than the one being closed. Used as the
        // general fallback (no LRU target or LRU points at a gone group).
        let fallback_buffer: Option<BufferId> = self.buffers().find_id(|bid, _| {
            bid != id
                && !self
                    .active_window()
                    .buffer_metadata
                    .get(&bid)
                    .map(|m| m.hidden_from_tabs)
                    .unwrap_or(false)
        });

        // Pick the BufferId that becomes the host split's `active_buffer`.
        // When `return_to_group` is set, `active_buffer` is a housekeeping
        // fiction — nothing renders it — so any existing buffer works; we
        // just need to avoid synthesizing a phantom `[No Name]` when a real
        // option exists. A synthetic buffer fires only when the editor has
        // literally no other buffer left.
        let return_to_group = match replacement_target {
            Some(crate::view::split::TabTarget::Group(leaf)) => Some(leaf),
            _ => None,
        };

        let direct_replacement = match replacement_target {
            Some(crate::view::split::TabTarget::Buffer(bid)) => Some(bid),
            _ => None,
        };

        // Prefer a buffer already keyed in the host split: `set_buffer_tab`
        // inserts a default BufferViewState for any new buffer tab, which
        // for hidden panel buffers becomes a shadow entry (cursor=0) that
        // the plugin-state snapshot could non-deterministically prefer over
        // the panel split's authoritative copy. Picking something already
        // keyed sidesteps that insert. (We clean up after the fact if a
        // shadow does get created — see the caller.)
        let already_keyed = return_to_group.and_then(|_| {
            self.active_window()
                .split_view_states()
                .get(&active_split)?
                .buffer_states()
                .map(|(bid, _)| *bid)
                .find(|&bid| bid != id)
        });

        // Absolute last-resort pool for the Group case: any buffer at all,
        // including hidden panel ones. The shadow cleanup in the caller keeps
        // those invisible.
        let any_remaining = return_to_group.and_then(|_| {
            self.windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .find_id(|bid, _| bid != id)
        });

        let (buffer, created_empty) = match direct_replacement
            .or(already_keyed)
            .or(fallback_buffer)
            .or(any_remaining)
        {
            Some(bid) => (bid, false),
            None => {
                // Editor invariants require at least one buffer at all times.
                // When the user opted out of auto-creating a visible empty
                // buffer on last close, mark the synthesized buffer as a
                // placeholder: hidden from tabs *and* skipped during pane
                // rendering, so the workspace genuinely looks blank.
                let new_id = self.new_buffer();
                if !self
                    .config
                    .editor
                    .auto_create_empty_buffer_on_last_buffer_close
                {
                    if let Some(meta) = self.active_window_mut().buffer_metadata.get_mut(&new_id) {
                        meta.hidden_from_tabs = true;
                        meta.synthetic_placeholder = true;
                    }
                }
                (new_id, true)
            }
        };

        CloseReplacement {
            buffer,
            created_empty,
            return_to_group,
        }
    }

    /// Remove every trace of a now-closed buffer from the active window's
    /// per-buffer maps: the buffer registry, cross-window attachments, event
    /// logs, semantic-token bookkeeping, the panel-id mapping, and each
    /// split's open-buffers / focus-history lists.
    fn purge_buffer_state(&mut self, id: BufferId) {
        // Widget panels painting into this buffer go with it — they are
        // editor-level state, so nothing below would have touched them.
        self.drop_widget_panels_for_buffer(id);
        self.windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .remove(&id);
        self.detach_buffer_from_all_windows(id);
        self.active_window_mut().event_logs.remove(&id);
        self.active_window_mut().seen_byte_ranges.remove(&id);
        self.active_window_mut().buffer_metadata.remove(&id);
        self.active_window_mut().status_bar_values.remove(&id);
        if let Some((request_id, _, _)) = self
            .active_window_mut()
            .semantic_tokens_in_flight
            .remove(&id)
        {
            self.active_window_mut()
                .pending_semantic_token_requests
                .remove(&request_id);
        }
        if let Some((request_id, _, _, _)) = self
            .active_window_mut()
            .semantic_tokens_range_in_flight
            .remove(&id)
        {
            self.active_window_mut()
                .pending_semantic_token_range_requests
                .remove(&request_id);
        }
        self.active_window_mut()
            .semantic_tokens_range_last_request
            .remove(&id);
        self.active_window_mut()
            .semantic_tokens_range_applied
            .remove(&id);
        self.active_window_mut()
            .semantic_tokens_full_debounce
            .remove(&id);

        // Remove buffer from the active window's panel_ids mapping
        // if it was a panel buffer. Prevents stale entries when the
        // same panel_id is reused later.
        self.panel_ids_mut().retain(|_, &mut buf_id| buf_id != id);

        // Remove buffer from all splits' open_buffers lists and focus history
        for view_state in self
            .active_window_mut()
            .split_view_states_mut()
            .values_mut()
        {
            // `remove_buffer` drops the tab and its focus-history entry.
            view_state.remove_buffer(id);
        }
    }

    /// Switch to the given buffer
    pub fn switch_buffer(&mut self, id: BufferId) {
        if self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .contains_key(&id)
            && id != self.active_buffer()
        {
            // Save current position before switching buffers
            self.active_window_mut()
                .position_history
                .commit_pending_movement();

            // Also explicitly record current position (in case there was no pending movement)
            let cursors = self.active_cursors();
            let position = cursors.primary().position;
            let anchor = cursors.primary().anchor;
            let buffer_id = self.active_buffer();
            let ph = &mut self.active_window_mut().position_history;
            ph.record_movement(buffer_id, position, anchor);
            ph.commit_pending_movement();

            self.set_active_buffer(id);
        }
    }

    /// Close the current tab in the current split view.
    /// If the tab is the last viewport of the underlying buffer, do the same as close_buffer
    /// (including triggering the save/discard prompt for modified buffers).
    ///
    /// When the active tab is a buffer group (the pane shows a group),
    /// this closes the entire group rather than the currently-focused inner
    /// panel buffer. Individual panels are internal details of the group —
    /// the user closes them all together by closing the group tab.
    pub fn close_tab(&mut self) {
        // If the active split has a group tab active, close the whole group
        // rather than just the focused panel buffer — only the Close-Tab
        // command (or keybinding) can express "close the group I'm viewing",
        // so this prelude stays here rather than in `close_tab_in_split`.
        let active_split = self.active_window().split_manager().active_split();
        if let Some(crate::view::split::TabTarget::Group(group_leaf_id)) = self
            .active_window()
            .split_view_states()
            .get(&active_split)
            .map(|vs| vs.active_target())
        {
            self.close_buffer_group_by_leaf(group_leaf_id);
            self.set_status_message(t!("buffer.tab_closed").to_string());
            return;
        }

        // Delegate to `close_tab_in_split` so the Close-Buffer command,
        // Alt+W, and the mouse × button all run the same code path —
        // there should be no difference in behavior between them. The tab
        // is the pane's: a group shown in a buffer's tab has a panel with
        // the keyboard, on a buffer that need not be the tab's.
        let buffer_id = match self
            .active_window()
            .split_view_states()
            .get(&active_split)
            .map(|vs| vs.active_target())
        {
            Some(crate::view::split::TabTarget::Buffer(b)) => b,
            _ => self.active_buffer(),
        };
        self.close_tab_in_split(buffer_id, active_split);
    }

    /// Close a specific tab (buffer) in a specific split.
    ///
    /// This is the single shared implementation used by:
    ///   * the mouse × button on a tab,
    ///   * the Close Buffer command (via `close_tab`),
    ///   * the Close Tab command and the `Alt+W` keybinding (via `close_tab`).
    ///
    /// All three paths should behave identically; keep new logic here.
    /// Returns true if the tab was closed without needing a prompt.
    pub fn close_tab_in_split(&mut self, buffer_id: BufferId, split_id: LeafId) -> bool {
        // If closing the focused terminal buffer, leave the Terminal key context.
        if self.active_window().key_context == crate::input::keybindings::KeyContext::Terminal
            && self.active_window().is_terminal_buffer(buffer_id)
        {
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        }

        // Count how many splits have this buffer in their open_buffers
        let buffer_in_other_splits = self
            .active_window()
            .split_view_states()
            .iter()
            .filter(|(&sid, view_state)| {
                sid != split_id
                    && view_state.has_buffer(buffer_id)
                    && !self.active_window().is_borrowing_panel(sid, buffer_id)
            })
            .count();

        // The tabs the close leaves in the split, group tabs included.
        let tabs_left = self.tabs_left_after_closing(split_id, buffer_id);

        let is_last_viewport = buffer_in_other_splits == 0;

        if is_last_viewport {
            // Last viewport of this buffer - need to close buffer entirely
            if let Some(state) = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)
            {
                if state.buffer.is_modified() {
                    // Buffer has unsaved changes - prompt for confirmation
                    let name = self.get_buffer_display_name(buffer_id);
                    let body = t!("prompt.buffer_modified", name = name).to_string();
                    let confirm = crate::view::confirm::Confirm::new(
                        t!("dialog.title.unsaved_changes").into_owned(),
                        body.clone(),
                        vec![
                            crate::view::confirm::Choice::new(
                                t!("dialog.btn.save").into_owned(),
                                t!("prompt.key.save").into_owned(),
                                crate::view::confirm::Tone::Safe,
                            ),
                            crate::view::confirm::Choice::new(
                                t!("dialog.btn.discard").into_owned(),
                                t!("prompt.key.discard").into_owned(),
                                crate::view::confirm::Tone::Destructive,
                            ),
                            crate::app::confirm_dialog::cancel(),
                        ],
                    );
                    self.start_confirm_prompt(
                        body,
                        PromptType::ConfirmCloseBuffer { buffer_id },
                        confirm,
                    );
                    return false;
                }
            }
            // If this is the only tab in this split AND there is another
            // EDITOR split, close the split rather than swap it to a fallback
            // buffer.  Mirrors `close_tab()` so mouse-click close and
            // Close Buffer/Close Tab commands behave the same — without
            // this, the × button leaves a leftover split showing some
            // unrelated buffer (observed with the Search/Replace panel).
            if self.close_split_if_sole_tab(split_id, buffer_id) {
                // handle_close_split also disposes the buffer-less split;
                // buffer lifetime cleanup happens via its own path.
                if let Err(e) = self.close_buffer(buffer_id) {
                    tracing::debug!(
                        "close_tab_in_split: buffer cleanup after split close failed: {}",
                        e
                    );
                }
                // Focus snapped to the surviving split via the low-level
                // split-collapse path; restore terminal mode for the now-active
                // buffer. Runs after `close_buffer` so its terminal-mode
                // teardown can't clobber the restore (issue #2485).
                self.sync_terminal_mode_to_active_buffer();
                self.set_status_message(t!("buffer.tab_closed").to_string());
                return true;
            }
            let (dock_present, this_is_dock) = self
                .windows
                .get(&self.active_window)
                .and_then(|w| w.buffers.splits())
                .map(|(mgr, _)| {
                    use crate::view::split::SplitRole;
                    let dock_present = mgr.find_leaf_by_role(SplitRole::UtilityDock).is_some();
                    let this_is_dock = mgr.leaf_role(split_id) == Some(SplitRole::UtilityDock);
                    (dock_present, this_is_dock)
                })
                .expect("active window must have a populated split layout");
            // Sole editor tab, a Utility Dock is the only other leaf: keep the
            // editor leaf alive but EMPTY (placeholder empty-state) instead of
            // collapsing it into the dock or adopting a dock terminal buffer
            // (issue #2283).
            if tabs_left == 0 && dock_present && !this_is_dock {
                if let Err(e) = self.close_tab_keeping_editor_leaf_empty(buffer_id, split_id) {
                    self.set_status_message(
                        t!("file.cannot_close", error = e.to_string()).to_string(),
                    );
                } else {
                    // Active buffer is now the hidden placeholder (non-terminal);
                    // drop any lingering Terminal key context.
                    self.sync_terminal_mode_to_active_buffer();
                    self.set_status_message(t!("buffer.tab_closed").to_string());
                }
                return true;
            }
            if let Err(e) = self.close_buffer(buffer_id) {
                self.set_status_message(t!("file.cannot_close", error = e.to_string()).to_string());
            } else {
                self.set_status_message(t!("buffer.tab_closed").to_string());
            }
        } else {
            use crate::view::split::TabTarget;

            // There are other viewports of this buffer — just remove it from
            // this split's tabs. Use the full tab list (open_buffers), which
            // includes group tabs (panels); `split_tabs`/`buffer_tab_ids_vec`
            // omits groups, so relying on it here would tear the split down
            // even when a group tab remains to fall back to (the "git log
            // disappears" bug).
            let targets: Vec<TabTarget> = self
                .active_window()
                .split_view_states()
                .get(&split_id)
                .map(|vs| vs.open_buffers.clone())
                .unwrap_or_default();

            let closing = TabTarget::Buffer(buffer_id);
            let closing_idx = targets.iter().position(|t| *t == closing).unwrap_or(0);
            let has_other_tab = targets.iter().any(|t| *t != closing);

            if !has_other_tab {
                // This is genuinely the only tab in this split — close it.
                self.handle_close_split(split_id.into());
                self.sync_terminal_mode_to_active_buffer();
                return true;
            }

            // Pick the tab to activate after removal: the one before the
            // closed tab (or the next one if we closed the first). This
            // mirrors the previous buffer-only behaviour but can also land
            // on a remaining group tab.
            let replacement = if closing_idx > 0 {
                targets[closing_idx - 1]
            } else {
                // First remaining target after the closed one.
                *targets
                    .iter()
                    .find(|t| **t != closing)
                    .expect("has_other_tab")
            };

            // Activate the replacement tab and drop the closed one. The buffer
            // case must move the split tree AND the view state's buffer tab
            // together: routing it through `set_pane_buffer` (not the tree-only
            // `set_split_buffer`) is the fix for the cursor desync — updating
            // only the tree stranded the view-state on the just-closed buffer,
            // so the cursor and render read its zeroed view-state while edits
            // applied to the tree's (different) buffer.
            match replacement {
                TabTarget::Buffer(replacement_buffer) => {
                    self.active_window_mut()
                        .set_pane_buffer(split_id, replacement_buffer);
                    // The replacement is active now, so removing the closed
                    // buffer also frees its keyed view-state (`remove_buffer`
                    // refuses to drop the state of whatever is still active).
                    if let Some(view_state) = self
                        .active_window_mut()
                        .split_view_states_mut()
                        .get_mut(&split_id)
                    {
                        view_state.remove_buffer(buffer_id);
                    }
                    // Activated through the split manager, bypassing the
                    // buffer-focus path; restore terminal mode for it. The
                    // group arm gets this inside `activate_group_tab`.
                    self.sync_terminal_mode_to_active_buffer();
                }
                TabTarget::Group(group_leaf) => {
                    // Drop the closed buffer's tab before activating the group,
                    // matching the original ordering for the group path.
                    if let Some(view_state) = self
                        .active_window_mut()
                        .split_view_states_mut()
                        .get_mut(&split_id)
                    {
                        view_state.remove_buffer(buffer_id);
                    }
                    self.activate_group_tab(split_id, group_leaf);
                    // The key context follows inside `activate_group_tab`.
                }
            }

            self.set_status_message(t!("buffer.tab_closed").to_string());
        }
        true
    }

    /// Close all other tabs in a split, keeping only the specified buffer
    pub fn close_other_tabs_in_split(&mut self, keep_buffer_id: BufferId, split_id: LeafId) {
        // Get the split's open buffers
        let split_tabs = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_ids_vec())
            .unwrap_or_default();

        // Close all tabs except the one we want to keep
        let tabs_to_close: Vec<_> = split_tabs
            .iter()
            .filter(|&&id| id != keep_buffer_id)
            .copied()
            .collect();

        let mut closed = 0;
        let mut skipped_modified = 0;
        for buffer_id in tabs_to_close {
            if self.close_tab_in_split_silent(buffer_id, split_id) {
                closed += 1;
            } else {
                skipped_modified += 1;
            }
        }

        // Make sure the kept buffer is active
        self.active_window_mut()
            .split_manager_mut()
            .set_split_buffer(split_id, keep_buffer_id);

        self.reseat_tab_scroll_for_split(split_id);
        self.set_batch_close_status_message(closed, skipped_modified);
    }

    /// Close tabs to the right of the specified buffer in a split
    pub fn close_tabs_to_right_in_split(&mut self, buffer_id: BufferId, split_id: LeafId) {
        // Get the split's open buffers
        let split_tabs = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_ids_vec())
            .unwrap_or_default();

        // Find the index of the target buffer
        let Some(target_idx) = split_tabs.iter().position(|&id| id == buffer_id) else {
            return;
        };

        // Close all tabs after the target
        let tabs_to_close: Vec<_> = split_tabs.iter().skip(target_idx + 1).copied().collect();

        let mut closed = 0;
        let mut skipped_modified = 0;
        for buf_id in tabs_to_close {
            if self.close_tab_in_split_silent(buf_id, split_id) {
                closed += 1;
            } else {
                skipped_modified += 1;
            }
        }

        self.reseat_tab_scroll_for_split(split_id);
        self.set_batch_close_status_message(closed, skipped_modified);
    }

    /// Close tabs to the left of the specified buffer in a split
    pub fn close_tabs_to_left_in_split(&mut self, buffer_id: BufferId, split_id: LeafId) {
        // Get the split's open buffers
        let split_tabs = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_ids_vec())
            .unwrap_or_default();

        // Find the index of the target buffer
        let Some(target_idx) = split_tabs.iter().position(|&id| id == buffer_id) else {
            return;
        };

        // Close all tabs before the target
        let tabs_to_close: Vec<_> = split_tabs.iter().take(target_idx).copied().collect();

        let mut closed = 0;
        let mut skipped_modified = 0;
        for buf_id in tabs_to_close {
            if self.close_tab_in_split_silent(buf_id, split_id) {
                closed += 1;
            } else {
                skipped_modified += 1;
            }
        }

        self.reseat_tab_scroll_for_split(split_id);
        self.set_batch_close_status_message(closed, skipped_modified);
    }

    /// Close all tabs in a split
    pub fn close_all_tabs_in_split(&mut self, split_id: LeafId) {
        // Get the split's open buffers
        let split_tabs = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_ids_vec())
            .unwrap_or_default();

        let mut closed = 0;
        let mut skipped_modified = 0;

        // Close all tabs (this will eventually close the split when empty)
        for buffer_id in split_tabs {
            if self.close_tab_in_split_silent(buffer_id, split_id) {
                closed += 1;
            } else {
                skipped_modified += 1;
            }
        }

        // If any modified tabs were skipped, the split survives with a reduced
        // tab list. Re-anchor its scroll offset so the surviving tabs stay in
        // view. (When the split was torn down entirely there's no state left to
        // adjust; the no-op is silent.)
        self.reseat_tab_scroll_for_split(split_id);
        self.set_batch_close_status_message(closed, skipped_modified);
    }

    /// Re-pin a split's tab-scroll offset around its currently-active buffer.
    ///
    /// Batch closes (Close Others / Close to Right / Close to Left / Close All)
    /// shrink the tab strip without going through `set_active_buffer`, so the
    /// scroll offset from the pre-close state can leave the surviving active
    /// tab off-screen — the user sees an empty tab bar after Close Others
    /// (sinelaw/fresh#2229). Calling this after a batch close re-runs the
    /// "make the active tab visible" math against the new tab list using the
    /// editor's effective tabs width. Silently no-ops if the split is gone.
    fn reseat_tab_scroll_for_split(&mut self, split_id: LeafId) {
        let Some(active_buffer) = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.splits())
            .and_then(|(mgr, _)| mgr.buffer_for_split(split_id))
        else {
            return;
        };
        let _ = active_buffer;
        self.active_window().reveal_active_tab(split_id);
    }

    /// Set status message for batch close operations
    fn set_batch_close_status_message(&mut self, closed: usize, skipped_modified: usize) {
        let message = match (closed, skipped_modified) {
            (0, 0) => t!("buffer.no_tabs_to_close").to_string(),
            (0, n) => t!("buffer.skipped_modified", count = n).to_string(),
            (n, 0) => t!("buffer.closed_tabs", count = n).to_string(),
            (c, s) => t!("buffer.closed_tabs_skipped", closed = c, skipped = s).to_string(),
        };
        self.set_status_message(message);
    }

    /// Close a tab silently (without setting status message)
    /// Used internally by batch close operations
    /// Returns true if the tab was closed, false if it was skipped (e.g., modified buffer)
    fn close_tab_in_split_silent(&mut self, buffer_id: BufferId, split_id: LeafId) -> bool {
        // If closing the focused terminal buffer, leave the Terminal key context.
        if self.active_window().key_context == crate::input::keybindings::KeyContext::Terminal
            && self.active_window().is_terminal_buffer(buffer_id)
        {
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        }

        // Count how many splits have this buffer in their open_buffers
        let buffer_in_other_splits = self
            .active_window()
            .split_view_states()
            .iter()
            .filter(|(&sid, view_state)| {
                sid != split_id
                    && view_state.has_buffer(buffer_id)
                    && !self.active_window().is_borrowing_panel(sid, buffer_id)
            })
            .count();

        // Get the split's open buffers
        let split_tabs = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_ids_vec())
            .unwrap_or_default();

        let is_last_viewport = buffer_in_other_splits == 0;

        if is_last_viewport {
            // Last viewport of this buffer - need to close buffer entirely
            // Skip modified buffers to avoid prompting during batch operations
            if let Some(state) = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)
            {
                if state.buffer.is_modified() {
                    // Skip modified buffers - don't close them
                    return false;
                }
            }
            // Batch close mirror of the interactive guard (issue #2283): if
            // this is the sole editor tab in this leaf and the only other leaf
            // is a Utility Dock, keep the editor leaf alive but empty rather
            // than letting `close_buffer`'s fallback adopt a dock terminal
            // buffer into it (which would re-introduce the eject during
            // Close All / Close Others).
            let (has_other_editor_splits, dock_present, this_is_dock) = self
                .windows
                .get(&self.active_window)
                .and_then(|w| w.buffers.splits())
                .map(|(mgr, _)| {
                    use crate::view::split::SplitRole;
                    let has_other_editor_splits = mgr.root().leaf_split_ids().iter().any(|&lid| {
                        lid != split_id && mgr.leaf_role(lid) != Some(SplitRole::UtilityDock)
                    });
                    let dock_present = mgr.find_leaf_by_role(SplitRole::UtilityDock).is_some();
                    let this_is_dock = mgr.leaf_role(split_id) == Some(SplitRole::UtilityDock);
                    (has_other_editor_splits, dock_present, this_is_dock)
                })
                .expect("active window must have a populated split layout");
            if split_tabs.len() <= 1 && !has_other_editor_splits && dock_present && !this_is_dock {
                if let Err(e) = self.close_tab_keeping_editor_leaf_empty(buffer_id, split_id) {
                    tracing::warn!("Failed to close buffer: {}", e);
                    return false;
                }
                return true;
            }
            if let Err(e) = self.close_buffer(buffer_id) {
                tracing::warn!("Failed to close buffer: {}", e);
            }
            true
        } else {
            // There are other viewports of this buffer - just remove from this split's tabs
            if split_tabs.len() <= 1 {
                // This is the only tab in this split - close the split
                self.handle_close_split(split_id.into());
                return true;
            }

            // Find replacement buffer for this split
            let current_idx = split_tabs
                .iter()
                .position(|&id| id == buffer_id)
                .unwrap_or(0);
            let replacement_idx = if current_idx > 0 { current_idx - 1 } else { 1 };
            let replacement_buffer = split_tabs.get(replacement_idx).copied();

            // Remove buffer from this split's tabs
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&split_id)
            {
                view_state.remove_buffer(buffer_id);
            }

            // Update the split to show the replacement buffer. Route
            // through set_pane_buffer to keep tree and SVS in lockstep.
            if let Some(replacement) = replacement_buffer {
                self.active_window_mut()
                    .set_pane_buffer(split_id, replacement);
            }
            true
        }
    }

    /// Switch to next buffer in current split's tabs
    pub fn next_buffer(&mut self) {
        self.cycle_tab(1);
    }

    /// Switch to previous buffer in current split's tabs
    pub fn prev_buffer(&mut self) {
        self.cycle_tab(-1);
    }

    /// Cycle through the active split's tab targets (buffers AND groups).
    /// Direction: +1 = next, -1 = previous.
    fn cycle_tab(&mut self, direction: i32) {
        use crate::view::split::TabTarget;

        let active_split = self.active_window().split_manager().active_split();
        let Some(view_state) = self.active_window().split_view_states().get(&active_split) else {
            return;
        };

        // Collect visible tab targets, filtering out hidden buffers.
        let targets: Vec<TabTarget> = view_state
            .open_buffers
            .iter()
            .copied()
            .filter(|t| match t {
                TabTarget::Buffer(id) => !self
                    .active_window()
                    .buffer_metadata
                    .get(id)
                    .map(|m| m.hidden_from_tabs)
                    .unwrap_or(false),
                TabTarget::Group(_) => true,
            })
            .collect();

        if targets.len() < 2 {
            return;
        }

        let current_target = view_state.active_target();
        let Some(idx) = targets.iter().position(|t| *t == current_target) else {
            return;
        };

        let next_idx = if direction > 0 {
            (idx + 1) % targets.len()
        } else if idx == 0 {
            targets.len() - 1
        } else {
            idx - 1
        };

        if targets[next_idx] == current_target {
            return;
        }

        // Save current position before switching
        self.active_window_mut()
            .position_history
            .commit_pending_movement();
        let cursors = self.active_cursors();
        let position = cursors.primary().position;
        let anchor = cursors.primary().anchor;
        let buffer_id = self.active_buffer();
        let ph = &mut self.active_window_mut().position_history;
        ph.record_movement(buffer_id, position, anchor);
        ph.commit_pending_movement();

        // Start the slide before the switch so the runner's cached
        // last-frame captures the OUTGOING tab's content. The new
        // content gets painted on the next render and the push fires
        // over it. Direction: next-tab pushes from the right, prev
        // from the left. Wraparound still follows the user's intent
        // (Next wraps right, Prev wraps left) so the animation
        // direction matches the keystroke rather than the idx delta.
        if let Some(area) = self.pane_or_group_content_rect(active_split) {
            self.active_window_mut()
                .animate_tab_switch(area, direction.signum());
        }

        match targets[next_idx] {
            TabTarget::Buffer(buffer_id) => {
                self.set_active_buffer(buffer_id);
            }
            TabTarget::Group(group_leaf_id) => {
                self.activate_group_tab(active_split, group_leaf_id);
            }
        }
    }

    /// Navigate back in position history
    pub fn navigate_back(&mut self) {
        // Set flag to prevent recording this navigation movement
        self.active_window_mut().in_navigation = true;

        // Commit any pending movement
        self.active_window_mut()
            .position_history
            .commit_pending_movement();

        // If we're at the end of history (haven't used back yet), save current position
        // so we can navigate forward to it later
        if self.active_window_mut().position_history.can_go_back()
            && !self.active_window_mut().position_history.can_go_forward()
        {
            let cursors = self.active_cursors();
            let position = cursors.primary().position;
            let anchor = cursors.primary().anchor;
            let buffer_id = self.active_buffer();
            let ph = &mut self.active_window_mut().position_history;
            ph.record_movement(buffer_id, position, anchor);
            ph.commit_pending_movement();
        }

        // Navigate to the previous position
        if let Some(entry) = self.active_window_mut().position_history.back() {
            let target_buffer = entry.buffer_id;
            let target_position = entry.position;
            let target_anchor = entry.anchor;

            // Switch to the target buffer
            if self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .contains_key(&target_buffer)
            {
                self.set_active_buffer(target_buffer);

                // Move cursor to the saved position
                let cursors = self.active_cursors();
                let cursor_id = cursors.primary_id();
                let old_position = cursors.primary().position;
                let old_anchor = cursors.primary().anchor;
                let old_sticky_column = cursors.primary().sticky_column;
                let event = Event::MoveCursor {
                    cursor_id,
                    old_position,
                    new_position: target_position,
                    old_anchor,
                    new_anchor: target_anchor,
                    old_sticky_column,
                    new_sticky_column: None, // Reset sticky column for navigation
                };
                let split_id = self.effective_active_split();
                self.active_window_mut()
                    .apply_event_to_buffer(target_buffer, split_id, &event);
                // Position-history entries can land anywhere in the buffer;
                // the viewport must scroll to the restored cursor or the user
                // sees the same page after Ctrl+- / Ctrl+= (#1689).
                self.active_window_mut()
                    .ensure_active_cursor_visible_for_navigation(true);
            }
        }

        // Clear the flag
        self.active_window_mut().in_navigation = false;
    }

    /// Navigate forward in position history
    pub fn navigate_forward(&mut self) {
        // Set flag to prevent recording this navigation movement
        self.active_window_mut().in_navigation = true;

        if let Some(entry) = self.active_window_mut().position_history.forward() {
            let target_buffer = entry.buffer_id;
            let target_position = entry.position;
            let target_anchor = entry.anchor;

            // Switch to the target buffer
            if self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .contains_key(&target_buffer)
            {
                self.set_active_buffer(target_buffer);

                // Move cursor to the saved position
                let cursors = self.active_cursors();
                let cursor_id = cursors.primary_id();
                let old_position = cursors.primary().position;
                let old_anchor = cursors.primary().anchor;
                let old_sticky_column = cursors.primary().sticky_column;
                let event = Event::MoveCursor {
                    cursor_id,
                    old_position,
                    new_position: target_position,
                    old_anchor,
                    new_anchor: target_anchor,
                    old_sticky_column,
                    new_sticky_column: None, // Reset sticky column for navigation
                };
                let split_id = self.effective_active_split();
                self.active_window_mut()
                    .apply_event_to_buffer(target_buffer, split_id, &event);
                // Position-history entries can land anywhere in the buffer;
                // the viewport must scroll to the restored cursor or the user
                // sees the same page after Ctrl+- / Ctrl+= (#1689).
                self.active_window_mut()
                    .ensure_active_cursor_visible_for_navigation(true);
            }
        }

        // Clear the flag
        self.active_window_mut().in_navigation = false;
    }

    /// Retain a closed terminal's rendered backing file so its scrollback
    /// stays searchable (Universal Search "Terminals" scope). Renames it to
    /// a unique `<stem>-closed-<epoch_ms>.txt` so a future terminal that
    /// reuses the same id can't clobber it, then bounds the retained set.
    /// Best-effort throughout — a failure just means that log isn't kept.
    fn retain_closed_terminal_backing(path: &std::path::Path) {
        use std::time::{SystemTime, UNIX_EPOCH};
        let Some(stem) = path.file_stem().and_then(|s| s.to_str()) else {
            return;
        };
        let Some(parent) = path.parent() else {
            return;
        };
        let epoch_ms = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_millis())
            .unwrap_or(0);
        let retained = parent.join(format!("{stem}-closed-{epoch_ms}.txt"));
        #[allow(clippy::let_underscore_must_use)]
        let _ =
            crate::app::terminal::terminal_backing_fs().rename(path.as_host(), retained.as_host());
        Self::gc_retained_terminal_backings(parent);
    }

    /// Prune the oldest retained (`-closed-`) terminal backing files in a
    /// directory so they don't grow without bound. Ordering uses the epoch
    /// embedded in the filename, so it needs no filesystem metadata. Live
    /// backing files (no `-closed-` marker) are never touched.
    fn gc_retained_terminal_backings(dir: &std::path::Path) {
        const MAX_RETAINED: usize = 200;
        let Ok(entries) = crate::app::terminal::terminal_backing_fs().read_dir(dir.as_host())
        else {
            return;
        };
        let mut retained: Vec<(u128, std::path::PathBuf)> = entries
            .into_iter()
            .filter_map(|e| {
                let rest = e.name.strip_suffix(".txt")?;
                let idx = rest.rfind("-closed-")?;
                let epoch: u128 = rest[idx + "-closed-".len()..].parse().ok()?;
                Some((epoch, e.path.into_path_buf()))
            })
            .collect();
        if retained.len() <= MAX_RETAINED {
            return;
        }
        retained.sort_by_key(|(epoch, _)| *epoch);
        let remove_count = retained.len() - MAX_RETAINED;
        for (_, p) in retained.into_iter().take(remove_count) {
            #[allow(clippy::let_underscore_must_use)]
            let _ = crate::app::terminal::terminal_backing_fs().remove_file(p.as_host());
        }
    }
}
