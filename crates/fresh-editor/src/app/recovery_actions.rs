//! Recovery and auto-save operations for the Editor.
//!
//! This module contains crash recovery and auto-save functionality:
//! - Starting/ending recovery sessions
//! - Checking for and listing recoverable files
//! - Recovering buffers from crash
//! - Auto-saving modified buffers
//! - Cleaning up recovery files

use anyhow::Result as AnyhowResult;
use fresh_editor_core::model::host_path::{AsHostPath, HostPathBuf};

use crate::model::event::BufferId;
use fresh_core::WindowId;
use fresh_i18n::t;
use std::path::{Path, PathBuf};

use super::Editor;
use crate::workspace_server::host::recovery::untitled_number;

impl Editor {
    /// Push the buffer's full current content to LSP after an out-of-band
    /// mutation (hot-exit recovery replay / crash-recovery replay). The
    /// replay paths edit the buffer directly via `buffer.delete` and
    /// `buffer.insert`, which don't route through the normal event log
    /// that also emits `didChange`. If LSP's `didOpen` already fired with
    /// the on-disk content, the server is left on a stale base and every
    /// position it returns is offset by the net byte delta.
    pub(crate) fn sync_lsp_after_recovery_replay(&mut self, buffer_id: BufferId) {
        self.active_window_mut()
            .sync_lsp_after_recovery_replay(buffer_id);
    }

    /// Start the recovery session (call on editor startup after recovery check)
    ///
    /// Clears out what interrupted in-place saves left in the top-level
    /// recovery directory and no longer need, whether or not recovery is on:
    /// saves stage there regardless (see
    /// [`crate::model::buffer::save::clean_up_inplace_write_recoveries`]).
    /// That directory is on this host, so it is swept through the local
    /// filesystem even when editing a remote one. What they kept that the
    /// user still has to decide about is then offered
    /// ([`Editor::offer_interrupted_save`]).
    pub fn start_recovery_session(&mut self) -> AnyhowResult<()> {
        let removed = crate::model::buffer::save::clean_up_inplace_write_recoveries(
            &*self.local_filesystem,
            &self.dir_context.recovery_dir(),
        );
        if removed > 0 {
            tracing::info!("Removed {removed} leftover in-place save file(s)");
        }
        self.offer_interrupted_save();
        Ok(())
    }

    /// End the recovery session cleanly (call on normal shutdown).
    ///
    /// Spans every workspace: exiting closes them all, and flushing only the
    /// active one is what let a quit from a clean workspace delete another's
    /// unsaved work (issue #3189).
    pub fn end_recovery_session(&mut self) -> AnyhowResult<()> {
        // Matters most for background workspaces: a buffer edited and
        // switched away from inside the auto-save interval has nothing on
        // disk at all until this runs.
        for window in self.windows.values_mut() {
            window.keep_what_has_no_entry();
        }
        for window_id in self.window_ids_sorted() {
            self.with_window_retargeted(window_id, |editor| {
                editor.save_pending_recovery_buffers()
            })?;
        }

        // Whatever is still modified now, the user never chose to discard:
        // the quit prompt's Discard clears the flags, so it is an exit that
        // asked nothing (Force Quit, a daemon shutting down, the GUI window
        // closing) or one hot exit let through. It is kept, `hot_exit` on or
        // off; what this editor held otherwise goes, and nothing it did not
        // hold is touched.
        let keep = self.recovery_ids_to_preserve();
        self.recovery_service.lock().unwrap().end_session(&keep);
        Ok(())
    }

    /// Flush a workspace's unsaved buffers before it is dropped, and let go
    /// of them: they stay in the store as that workspace's unsaved work, for
    /// whichever editor shows it next.
    ///
    /// `close_window` asks nothing about unsaved changes — that confirmation
    /// belongs to the Orchestrator UI driving the close, not to a function the
    /// plugin calls once the user has decided. This layer's job is only to
    /// leave the content somewhere recoverable (issue #3189).
    ///
    /// Done whatever `hot_exit` says: nobody chose to discard this work, and
    /// holding it would have the exit delete it.
    pub(crate) fn flush_window_recovery(&mut self, window_id: WindowId) -> AnyhowResult<usize> {
        let Some(window) = self.windows.get_mut(&window_id) else {
            return Ok(0);
        };
        window.keep_what_has_no_entry();
        let flushed = self.with_window_retargeted(window_id.clone(), |editor| {
            editor.save_pending_recovery_buffers()
        })?;
        let Some(window) = self.windows.get(&window_id) else {
            return Ok(flushed);
        };
        let mut service = self.recovery_service.lock().unwrap();
        for (buffer_id, meta) in window.buffer_metadata.iter() {
            let Some(id) = &meta.recovery_id else {
                continue;
            };
            let modified = window
                .buffers
                .get(buffer_id)
                .is_some_and(|state| state.buffer.is_modified());
            if modified {
                if let Err(e) = service.release(id) {
                    tracing::warn!("Failed to keep recovery entry {id} of a closed workspace: {e}");
                }
            } else if let Some(dir) = service.entry_dir(id) {
                if let Err(e) = crate::services::recovery::RecoveryService::delete_entry_dir(&dir) {
                    tracing::warn!("Failed to delete recovery entry {id}: {e}");
                }
            }
        }
        Ok(flushed)
    }

    /// The recovery ids of the buffers still holding unsaved work, across
    /// every open workspace: what a clean exit keeps.
    fn recovery_ids_to_preserve(&self) -> std::collections::HashSet<String> {
        let mut out = std::collections::HashSet::new();
        for window in self.windows.values() {
            for (buffer_id, meta) in window.buffer_metadata.iter() {
                if meta.hidden_from_tabs || meta.is_virtual() {
                    continue;
                }
                let Some(state) = window.buffers.get(buffer_id) else {
                    continue;
                };
                if !state.buffer.is_modified() {
                    continue;
                }
                let is_unnamed = meta.file_path().is_none_or(|p| p.as_os_str().is_empty());
                if is_unnamed && state.buffer.total_bytes() == 0 {
                    continue;
                }
                if let Some(id) = &meta.recovery_id {
                    out.insert(id.clone());
                }
            }
        }
        out
    }

    /// Hold this editor's lock on every local file it has a tab on, and let
    /// go of those it has closed. A file another running editor has open is
    /// read-only here until that one lets it go, so no file ever has a
    /// second version to keep or to save over the first.
    /// Let go of every file lock now, for an editor about to be dropped
    /// while another is built in its place (the web UI's reset).
    pub fn release_file_locks(&mut self) {
        self.recovery_service
            .lock()
            .unwrap()
            .keep_file_locks(&std::collections::HashSet::new());
    }

    pub(crate) fn sync_file_locks(&mut self) {
        use crate::services::recovery::FileLock;
        let open: Vec<(WindowId, BufferId, PathBuf, bool)> = self
            .windows
            .iter()
            .filter(|(_, w)| w.machine() == crate::services::authority::Machine::ThisComputer)
            .flat_map(|(id, w)| {
                w.file_buffers(true).map(move |(buffer_id, file)| {
                    let modified = w
                        .buffers
                        .get(&buffer_id)
                        .is_some_and(|state| state.buffer.is_modified());
                    (id.clone(), buffer_id, file.to_path_buf(), modified)
                })
            })
            .collect();
        let locks: Vec<FileLock> = {
            let mut service = self.recovery_service.lock().unwrap();
            if !service.is_enabled() {
                return;
            }
            let paths: std::collections::HashSet<PathBuf> =
                open.iter().map(|(_, _, path, _)| path.clone()).collect();
            service.keep_file_locks(&paths);
            open.iter()
                .map(|(_, _, path, _)| service.lock_file(path))
                .collect()
        };
        // Files this editor just got: the editor that let them go may have
        // kept unsaved work on them, which comes here now rather than wait
        let mut released: Vec<(WindowId, PathBuf)> = Vec::new();
        for ((window_id, buffer_id, path, modified), lock) in open.into_iter().zip(locks) {
            let Some(window) = self.windows.get_mut(&window_id) else {
                continue;
            };
            let Some(meta) = window.buffer_metadata.get_mut(&buffer_id) else {
                continue;
            };
            let name = path
                .file_name()
                .map(|n| n.to_string_lossy().into_owned())
                .unwrap_or_default();
            let message = match (lock, meta.open_elsewhere) {
                // This editor's own unsaved work is never locked away from it
                (FileLock::Elsewhere { pid }, None) if !modified => {
                    meta.open_elsewhere = Some(meta.read_only);
                    window.mark_buffer_read_only(buffer_id, true);
                    let pid = pid.map_or_else(|| "?".to_string(), |pid| pid.to_string());
                    t!("buffer.open_in_other_editor", file = name, pid = pid)
                }
                (FileLock::Ours, Some(was_read_only)) => {
                    meta.open_elsewhere = None;
                    window.mark_buffer_read_only(buffer_id, was_read_only);
                    released.push((window_id, path));
                    t!("buffer.open_in_other_editor_released", file = name)
                }
                _ => continue,
            };
            self.set_status_message(message.to_string());
        }
        if !self.adopting_recovery {
            for (window_id, path) in released {
                self.adopt_recovery_for_window(
                    window_id,
                    Some(std::slice::from_ref(&path)),
                    AdoptScope::OpenFiles,
                );
            }
        }
    }

    /// The ids of this editor's windows on the active window's root.
    fn open_workspace_ids_for_active(&self) -> std::collections::HashSet<WindowId> {
        let root = &self.active_window().root;
        self.windows
            .values()
            .filter(|w| &w.root == root)
            .map(|w| w.id.clone())
            .collect()
    }

    /// Restore into window `id` the unsaved work no running editor holds
    /// that is its to show (see [`AdoptScope`]): what a clean exit kept,
    /// what a crash left, what a launch of any kind left.
    ///
    /// A file's unsaved work is its document's, which the window's
    /// workspace server restores: into a document when it is opened, into
    /// one the window holds when the work is let go later (another editor
    /// had the file open: [`Self::recover_open_files`]), and the rest last
    /// edited on the window's root as documents the window then shows
    /// ([`Self::show_unshown_docs`]), untitled documents (a browser's, an
    /// unsaved copy of a file) among them. The editor restores only its own
    /// unnamed buffers' work, which is no document of a server.
    ///
    /// Work is the workspace's it was last edited or opened in, whichever
    /// window asks first and whatever the saved layouts say: another saved
    /// workspace's is left to it. That of none that is saved goes to the
    /// first on its root. [`AdoptScope::Root`] shows every workspace's, each
    /// staying that one's until it is edited.
    ///
    /// `only` limits it to the work for those files.
    ///
    /// A window in the background gets its content only into the file
    /// buffers it already has; the rest waits for it to be switched to,
    /// since opening tabs there would have nowhere to show them.
    pub(crate) fn adopt_recovery_for_window(
        &mut self,
        id: WindowId,
        only: Option<&[PathBuf]>,
        scope: AdoptScope,
    ) -> usize {
        let foreground = id == self.active_window;
        self.with_window_retargeted(id, |editor| {
            editor.adopt_recovery_for_active_window(only, foreground, scope)
        })
    }

    fn adopt_recovery_for_active_window(
        &mut self,
        only: Option<&[PathBuf]>,
        open_tabs: bool,
        scope: AdoptScope,
    ) -> usize {
        if !self.recovery_service.lock().unwrap().is_enabled() {
            return 0;
        }
        let window = self.active_window();
        // A window not connected yet holds a placeholder: its work waits for
        // the machine it is on
        let unnamed =
            if scope == AdoptScope::OpenFiles || window.machine() != window.authority().machine {
                Vec::new()
            } else {
                self.recovery_service.lock().unwrap().list_for_workspace(
                    &window.id,
                    &window.root,
                    &window.machine(),
                    self.open_workspace_ids_for_active(),
                    &crate::workspace::all_workspace_ids(),
                    scope == AdoptScope::Root,
                )
            };

        let nested = std::mem::replace(&mut self.adopting_recovery, true);
        let mut adopted = self.recover_open_files(only, open_tabs);
        for entry in unnamed {
            // A file's, or an untitled document's, is the server's, below
            if entry.metadata.original_path.is_none()
                && untitled_number(&entry).is_none()
                && self.adopt_recovery_entry(entry, open_tabs, scope)
            {
                adopted += 1;
            }
        }
        adopted += self.show_unshown_docs(only, open_tabs, scope);
        self.adopting_recovery = nested;
        if adopted > 0 {
            tracing::info!(
                "Restored {adopted} unsaved buffer(s) into workspace {}",
                self.active_window
            );
        }
        adopted
    }

    /// Have the active window's workspace server bring back into the
    /// documents of the files the window has open (those of `only`) the
    /// unsaved text kept for them that nobody held when they were opened —
    /// another editor had the file open, and let it go (`doc.recover`). It
    /// comes as an edit from the server, taken here at once; or, when the
    /// document holds unsaved work of its own or its file changed on disk
    /// since, as an untitled copy beside it, shown here in a window in
    /// front (one behind shows it once switched to). A file another editor
    /// has open is that editor's to restore into. Returns how many it
    /// brought back.
    fn recover_open_files(&mut self, only: Option<&[PathBuf]>, open_tabs: bool) -> usize {
        let window = self.active_window();
        let Some(docs) = window.authority().shared_docs.clone() else {
            return 0;
        };
        let held: Vec<(BufferId, u64)> = window
            .tab_file_buffers()
            .filter(|(buffer_id, file)| {
                only.is_none_or(|paths| paths.iter().any(|p| p.as_path() == *file))
                    && window
                        .buffer_metadata
                        .get(buffer_id)
                        .is_none_or(|meta| meta.open_elsewhere.is_none())
            })
            .filter_map(|(buffer_id, _)| {
                let (_, doc) = window.shared_doc_of_buffer(buffer_id)?;
                Some((buffer_id, doc))
            })
            .collect();
        if held.is_empty() {
            return 0;
        }
        let id = self.active_window.clone();
        // What the server has of them is what they show.
        if !self.settle_shared_docs(id.clone()) {
            tracing::warn!(
                "Unsaved work not restored: the workspace server did not take the edits"
            );
            return 0;
        }
        let recovered = match docs.recover(held.iter().map(|(_, doc)| *doc).collect()) {
            Ok(recovered) => recovered,
            Err(e) => {
                tracing::warn!("The workspace server did not restore unsaved work: {e:#}");
                return 0;
            }
        };
        let mut restored = 0;
        for doc in recovered {
            if let Some(&(buffer_id, _)) = held.iter().find(|(_, held)| *held == doc.doc) {
                // Its edit, taken now.
                self.sync_shared_doc(id.clone(), buffer_id);
                restored += 1;
            } else if let (Some(n), true) = (doc.untitled, open_tabs) {
                if self.show_unshown_untitled(n, doc.copy_of.map(PathBuf::from)) {
                    restored += 1;
                }
            }
        }
        restored
    }

    /// Show the documents of the active window's workspace server that hold
    /// unsaved text no client shows — what the server restored from
    /// recovery when the workspace started, or kept when a client let them
    /// go — as the store's entries are shown: a file's in a tab opened for
    /// it, an untitled one (an unsaved copy of a file that changed on disk
    /// since, among them) in a buffer of its own. Only into a window in
    /// front, and not for a file launch, which is about the files it names.
    /// Returns how many it showed.
    fn show_unshown_docs(
        &mut self,
        only: Option<&[PathBuf]>,
        open_tabs: bool,
        scope: AdoptScope,
    ) -> usize {
        if !open_tabs || scope == AdoptScope::OpenFiles {
            return 0;
        }
        let Some(docs) = self.active_window().authority().shared_docs.clone() else {
            return 0;
        };
        let unshown =
            match docs.unshown(self.active_window().as_served(), scope == AdoptScope::Root) {
                Ok(unshown) => unshown,
                Err(e) => {
                    tracing::warn!("The workspace server's unsaved documents are not shown: {e:#}");
                    return 0;
                }
            };
        let mut shown = 0;
        for doc in unshown {
            if let Some(path) = doc.path.map(PathBuf::from) {
                if !only.is_none_or(|paths| paths.contains(&path)) {
                    continue;
                }
                // Opening it would go to the workspace that has it open
                if self.file_open_in_other_window(&path).is_some() {
                    continue;
                }
                match self.open_file(&path) {
                    Ok(_) => shown += 1,
                    Err(e) => {
                        if let Some(confirmation) =
                            e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                        {
                            self.start_large_file_encoding_confirmation(confirmation);
                        } else {
                            tracing::warn!(
                                "Failed to open {} to show its unsaved changes: {e}",
                                path.display()
                            );
                        }
                    }
                }
            } else if let (Some(n), None) = (doc.untitled, only) {
                if self.show_unshown_untitled(n, doc.copy_of.map(PathBuf::from)) {
                    shown += 1;
                }
            }
        }
        shown
    }

    /// Show untitled document `n` of the active window's workspace server,
    /// which holds unsaved text no client shows, in a buffer of its own:
    /// an unsaved copy of `copy_of`, when it is one. Whether it did.
    fn show_unshown_untitled(&mut self, n: u64, copy_of: Option<PathBuf>) -> bool {
        let buffer_id = match &copy_of {
            Some(_) => self.new_buffer(),
            None => self.buffer_for_recovered_unnamed(),
        };
        if let Err(e) = self.active_window_mut().join_shared_untitled(buffer_id, n) {
            tracing::warn!("Failed to show unsaved document Untitled-{n}: {e:#}");
            return false;
        }
        if let Some(original_path) = copy_of {
            self.name_unsaved_copy(buffer_id, &original_path);
            self.set_status_message(format!(
                "{} changed on disk; its unsaved changes are in a copy beside it",
                original_path.display()
            ));
        }
        true
    }

    /// Buffer `buffer_id` is an unsaved copy of `original_path`.
    fn name_unsaved_copy(&mut self, buffer_id: BufferId, original_path: &Path) {
        if let Some(meta) = self.active_window_mut().buffer_metadata.get_mut(&buffer_id) {
            meta.display_name = format!("{} (unsaved copy)", display_name(original_path));
        }
    }

    /// Restore an unnamed buffer's entry into the active window, in front:
    /// into the launch's empty scratch buffer, else a new one. Returns
    /// whether it did.
    fn adopt_recovery_entry(
        &mut self,
        entry: crate::services::recovery::RecoveryEntry,
        open_tabs: bool,
        scope: AdoptScope,
    ) -> bool {
        use crate::services::recovery::{Taken, Taking};

        if !open_tabs {
            return false;
        }
        let taking = self.recovery_service.lock().unwrap().take(&entry, None);
        let Taking::Taken(taken) = taking else {
            return false;
        };
        let Taken {
            entry,
            content,
            copy_of: _,
            incomplete,
        } = *taken;
        if let Some((found, expected)) = incomplete {
            self.set_status_message(format!(
                "Recovered an unsaved buffer incompletely: {found} of {expected} \
                 bytes. The end is missing — check before saving."
            ));
        }
        let buffer_id = self.buffer_for_recovered_unnamed();
        self.fill_from_recovery(buffer_id, content, &entry);
        if let Some(original_path) = &entry.metadata.copy_of {
            self.name_unsaved_copy(buffer_id, original_path);
        }
        match scope {
            AdoptScope::Root => {}
            AdoptScope::Picked => self.active_window().own_recovery_entry(&entry),
            AdoptScope::Workspace | AdoptScope::OpenFiles => {
                self.active_window().take_recovery_entry(&entry)
            }
        }
        true
    }

    /// Replace `buffer_id`'s content with what `entry` kept, and make the
    /// buffer the one that entry backs.
    fn fill_from_recovery(
        &mut self,
        buffer_id: BufferId,
        content: crate::services::recovery::Content,
        entry: &crate::services::recovery::RecoveryEntry,
    ) {
        let Some(state) = self.buffers_mut().get_mut(&buffer_id) else {
            return;
        };
        crate::services::recovery::fill(&mut state.buffer, content);
        state.buffer.set_backed_by(entry.handle());
        // Wholesale replacement, never described as edit damage.
        // See `WrapIndex::damage_all`.
        state.wrap_indices.damage_all();
        if let Some(log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
            log.clear_saved_position();
        }
        if let Some(meta) = self.active_window_mut().buffer_metadata.get_mut(&buffer_id) {
            meta.recovery_id = Some(entry.id.clone());
        }
        self.sync_lsp_after_recovery_replay(buffer_id);
    }

    /// The buffer an unnamed buffer's recovered content goes into: the
    /// launch's own empty scratch buffer while it is the active one and
    /// untouched, the way opening a file takes it over, else a new one.
    /// A new one beside it left an extra empty "[No Name]" tab after every
    /// restore (issue #3401).
    fn buffer_for_recovered_unnamed(&mut self) -> BufferId {
        let active = self.active_buffer();
        if self.active_window().is_pristine_scratch(active) {
            active
        } else {
            self.new_buffer()
        }
    }

    /// Restore the hot-exit content into the active window when the session
    /// restore is opted out (`--no-restore`, or
    /// `editor.restore_previous_session = false`), so the user does not lose
    /// in-progress work just because they asked to skip restoring the
    /// workspace layout. Returns the number of buffers restored.
    pub fn try_restore_hot_exit_buffers(&mut self) -> AnyhowResult<usize> {
        Ok(self.adopt_recovery_for_window(self.active_window.clone(), None, AdoptScope::Root))
    }

    /// Perform auto-recovery-save for all modified buffers if needed.
    /// Called frequently (every frame); rate-limited by `auto_recovery_save_interval_secs`.
    ///
    /// Sweeps every workspace. An active-window-only sweep left a
    /// backgrounded buffer with recovery data no newer than the last tick it
    /// was on screen for, so a crash — which, unlike a clean exit, gets no
    /// chance to flush — lost everything typed since (issue #3189).
    ///
    /// Close to free: a background window's buffers cannot go
    /// `recovery_pending` again without edits, and edits only happen while
    /// active, so each is written once after the switch and then skipped.
    ///
    /// One editor-wide tick off the active window's clock, with every window's
    /// stamp advanced together so a later switch doesn't re-tick on a stale
    /// timer.
    pub fn auto_recovery_save_dirty_buffers(&mut self) -> AnyhowResult<usize> {
        if !self.recovery_service.lock().unwrap().is_enabled() {
            return Ok(0);
        }

        // On a clock of their own: an editor waiting for another to let a
        // file go shouldn't wait as long as the backup interval
        const LOCK_SYNC_INTERVAL: std::time::Duration = std::time::Duration::from_secs(2);
        let now = self.time_source.now();
        if self
            .last_lock_sync
            .is_none_or(|last| now.saturating_duration_since(last) >= LOCK_SYNC_INTERVAL)
        {
            self.last_lock_sync = Some(now);
            self.sync_file_locks();
        }

        let interval = std::time::Duration::from_secs(
            self.config.editor.auto_recovery_save_interval_secs as u64,
        );
        if self
            .time_source
            .elapsed_since(self.active_window().last_auto_recovery_save)
            < interval
        {
            return Ok(0);
        }

        self.save_workspaces_with_new_work();
        let mut saved = 0;
        for window_id in self.window_ids_sorted() {
            saved += self.with_window_retargeted(window_id, |editor| {
                editor.save_pending_recovery_buffers()
            })?;
        }
        let now = self.time_source.now();
        for window in self.windows.values_mut() {
            window.last_auto_recovery_save = now;
        }
        Ok(saved)
    }

    /// Save every workspace that has unsaved work and is not saved yet: work belongs to a saved workspace, so that after a
    /// crash it is there to come back to. Not in a session that saves none
    /// (`fresh FILE`, `--no-restore`).
    pub(crate) fn save_workspaces_with_new_work(&mut self) {
        if !self.workspace_persistence_enabled || self.file_launch {
            return;
        }
        let unsaved: Vec<WindowId> = self
            .windows
            .values()
            .filter(|window| {
                window.buffers.iter().any(|(buffer_id, state)| {
                    state.buffer.is_modified()
                        && window
                            .buffer_metadata
                            .get(buffer_id)
                            .is_some_and(|meta| !meta.hidden_from_tabs && !meta.is_virtual())
                }) && !window.is_saved()
            })
            .map(|window| window.id.clone())
            .collect();
        for id in unsaved {
            self.checkpoint_window_workspace(id);
        }
    }

    /// Save all buffers marked `recovery_pending` to recovery storage, and
    /// delete the entries of buffers with no unsaved work left (undone back
    /// to the saved state, reverted), which a crash would otherwise bring
    /// back as unsaved. Shared by the periodic auto-save and the exit flush.
    fn save_pending_recovery_buffers(&mut self) -> AnyhowResult<usize> {
        if !self.recovery_service.lock().unwrap().is_enabled() {
            return Ok(0);
        }

        // Skip composite/hidden buffers — they are not real user content.
        let mut pending = Vec::new();
        let mut resolved = Vec::new();
        // A buffer that is a workspace server's document: its unsaved text
        // is the server's to keep, with every client's edits in it
        // (`workspace_server::host::recovery`). An entry of this editor's
        // own it still holds (restored into it before) goes once the
        // server has written its.
        let mut shared_pending = Vec::new();
        let mut shared_held = Vec::new();
        for (buffer_id, state) in self.buffers().iter() {
            if state.is_composite_buffer {
                continue;
            }
            let Some(meta) = self.active_window().buffer_metadata.get(buffer_id) else {
                continue;
            };
            if meta.hidden_from_tabs || meta.is_virtual() {
                continue;
            }
            if self.active_window().buffers.docs().contains_key(buffer_id) {
                if state.buffer.is_recovery_pending() {
                    shared_pending.push(*buffer_id);
                }
                if meta.recovery_id.is_some() {
                    shared_held.push(*buffer_id);
                }
                continue;
            }
            if !state.buffer.is_modified() {
                if meta.recovery_id.is_some() {
                    resolved.push(*buffer_id);
                }
            } else if state.buffer.is_recovery_pending() {
                pending.push(*buffer_id);
            }
        }
        for buffer_id in resolved {
            self.delete_buffer_recovery(buffer_id)?;
        }

        let mut saved_count = 0;
        // Every tick, edits here or not: the server's documents are edited
        // by its other clients too (browsers), and this clock paces it.
        if self.active_window().authority().shared_docs.is_some() {
            let window = self.active_window.clone();
            if self.write_shared_recovery(window) {
                for buffer_id in &shared_pending {
                    if let Some(state) = self.buffers_mut().get_mut(buffer_id) {
                        state.buffer.set_recovery_pending(false);
                    }
                }
                saved_count += shared_pending.len();
                for buffer_id in shared_held {
                    self.delete_buffer_recovery(buffer_id)?;
                }
            }
        }
        for buffer_id in pending {
            let window = self.active_window_mut();
            let Some(meta) = window.buffer_metadata.get_mut(&buffer_id) else {
                continue;
            };
            let recovery_id = meta
                .recovery_id
                .get_or_insert_with(crate::services::recovery::RecoveryService::new_entry_id)
                .clone();
            if self.save_buffer_to_recovery(&buffer_id, &recovery_id)? {
                saved_count += 1;
            }
        }
        Ok(saved_count)
    }

    /// Check if the active buffer is marked dirty for auto-recovery-save
    /// Used for testing to verify that edits properly trigger recovery tracking
    pub fn is_active_buffer_recovery_dirty(&self) -> bool {
        if let Some(state) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&self.active_buffer())
        {
            state.buffer.is_recovery_pending()
        } else {
            false
        }
    }

    /// Delete recovery for a buffer (call after saving or closing), and
    /// retire its id: the next backup of this buffer starts a new entry, so
    /// the delete — which runs off the main loop — can never land on it.
    pub fn delete_buffer_recovery(&mut self, buffer_id: BufferId) -> AnyhowResult<()> {
        let window = self.active_window_mut();
        let recovery_id = window
            .buffer_metadata
            .get_mut(&buffer_id)
            .and_then(|meta| meta.recovery_id.take());
        if let Some(state) = window.buffers.get_mut(&buffer_id) {
            state.buffer.set_recovery_pending(false);
            state.buffer.clear_hot_exit_entry();
        }
        let Some(recovery_id) = recovery_id else {
            return Ok(());
        };
        let dir = self
            .recovery_service
            .lock()
            .unwrap()
            .entry_dir(&recovery_id);
        if let Some(dir) = dir {
            self.delete_recovery_entry_dir(dir);
        }
        Ok(())
    }

    /// Delete the entry this editor keeps in `dir`.
    fn delete_recovery_entry_dir(&mut self, dir: PathBuf) {
        // The delete is disk I/O — off-loop. Failure is logged, not
        // returned: the stale recovery file costs one spurious restore,
        // never a hung close.
        self.spawn_off_loop_effect("delete_buffer_recovery", move || {
            if let Err(e) = crate::services::recovery::RecoveryService::delete_entry_dir(&dir) {
                tracing::warn!("off-loop recovery delete failed: {}", e);
            }
        });
    }

    /// Save a single buffer's content to recovery storage.
    ///
    /// Its whole text: a buffer that is no document of the workspace server
    /// has no file. Returns true if a save was performed, false if skipped.
    fn save_buffer_to_recovery(
        &mut self,
        buffer_id: &BufferId,
        recovery_id: &str,
    ) -> AnyhowResult<bool> {
        // Read before the mutable borrow of the buffer state below
        let window = self.active_window();
        let (workspace, saved) = (window.id.clone(), window.is_saved());
        let (root, machine) = (window.root.clone(), window.machine());
        let recovery_service = std::sync::Arc::clone(&self.recovery_service);
        let Some(state) = self.buffers_mut().get_mut(buffer_id) else {
            return Ok(false);
        };
        let home = crate::services::recovery::Home {
            workspace: &workspace,
            saved,
            root: &root,
            machine: &machine,
        };
        let written = recovery_service.lock().unwrap().back_up(
            home,
            recovery_id,
            &mut state.buffer,
            None,
            None,
        )?;
        Ok(written)
    }

    /// Offer the user a copy an interrupted in-place save kept (issue
    /// #3383), the oldest first: the save may have left its file torn, and
    /// the copy may be the only intact version of what was being saved.
    /// Asked with a dialog — restore the file from the copy, show the
    /// difference (closing the dialog so the diff can be read), discard the
    /// copy, or decide later. A copy still waiting is asked about again by
    /// the "Review Interrupted Saves" command, and at the next session start.
    /// Called when a session starts, and again after each decision
    /// until none is left. Leaves a prompt that is already up alone.
    ///
    /// Like the cleanup, this reads the top-level recovery directory through
    /// the local filesystem: in-place saves only happen to local files.
    pub(crate) fn offer_interrupted_save(&mut self) {
        if self.active_window().prompt.is_none() {
            self.prompt_next_interrupted_save();
        }
    }

    /// The "Review Interrupted Saves" command: ask again about a copy an
    /// interrupted save kept that is still waiting for a decision (after
    /// "Later", or after reading its diff), or say that none is.
    pub(crate) fn review_interrupted_saves(&mut self) {
        if !self.prompt_next_interrupted_save() {
            self.set_status_message(fresh_i18n::t!("interrupted_save.none_waiting").into_owned());
        }
    }

    /// The "Recover Unsaved Buffer" command: list every unnamed buffer's
    /// unsaved work no running editor holds, whichever workspace, folder and
    /// machine it was left in, there or not any more.
    pub(crate) fn start_recover_unsaved_prompt(&mut self) {
        use crate::input::commands::Suggestion;
        use fresh_i18n::t;

        let kept = self.recovery_service.lock().unwrap().list_unnamed();
        let suggestions: Vec<Suggestion> = kept
            .into_iter()
            .map(|kept| {
                let text = kept.text.unwrap_or_else(|| "(can't be read)".into());
                let mut suggestion = Suggestion::new(kept.entry.id.clone(), text);
                suggestion.description = Some(kept.place);
                suggestion.value = Some(kept.entry.id);
                suggestion
            })
            .collect();
        if suggestions.is_empty() {
            self.set_status_message(t!("status.no_unsaved_buffers").into_owned());
            return;
        }
        self.set_prompt(crate::view::prompt::Prompt::with_suggestions(
            t!("prompt.label.recover_unsaved_buffer").into_owned(),
            crate::view::prompt::PromptType::RecoverUnsavedBuffer,
            suggestions,
        ));
        if let Some(prompt) = self.active_window_mut().prompt.as_mut() {
            prompt.select_suggestion(Some(0));
        }
    }

    /// Bring back the entry `id` picked from that list into the active
    /// window, whose workspace's work it now is.
    pub(crate) fn recover_unsaved_buffer(&mut self, id: &str) {
        let kept = self.recovery_service.lock().unwrap().list_unnamed();
        let Some(picked) = kept.into_iter().find(|kept| kept.entry.id == id) else {
            // Another editor took it since it was listed
            self.set_status_message(fresh_i18n::t!("status.no_unsaved_buffers").into_owned());
            return;
        };
        if !self.adopt_recovery_entry(picked.entry, true, AdoptScope::Picked) {
            self.set_status_message(format!(
                "That unsaved buffer can't be brought back; it is kept: {}",
                picked.place
            ));
        }
    }

    /// Open the dialog for the oldest kept copy, if there is one.
    fn prompt_next_interrupted_save(&mut self) -> bool {
        let recovery_dir = self.dir_context.recovery_dir();
        if let Some(recovery) = crate::model::buffer::save::kept_inplace_write_recoveries(
            &*self.local_filesystem,
            &recovery_dir,
        )
        .into_iter()
        .next()
        {
            self.prompt_interrupted_save(recovery.dest_path, recovery.temp_path);
            return true;
        }
        false
    }

    fn prompt_interrupted_save(&mut self, dest_path: PathBuf, copy_path: PathBuf) {
        use crate::view::confirm::{Choice, Confirm, Tone};
        use fresh_i18n::t;

        let name = display_name(&dest_path);
        let body = t!("interrupted_save.body", name = &name).into_owned();
        let mut choices = vec![Choice::new(
            t!("dialog.btn.restore").into_owned(),
            "restore",
            Tone::Destructive,
        )];
        let can_diff = self.can_diff_interrupted_save(&dest_path, &copy_path);
        if can_diff {
            choices.push(Choice::new(
                t!("dialog.btn.show_diff").into_owned(),
                "diff",
                Tone::Safe,
            ));
        }
        choices.push(Choice::new(
            t!("dialog.btn.discard").into_owned(),
            "discard",
            Tone::Destructive,
        ));
        choices.push(Choice::new(
            t!("dialog.btn.later").into_owned(),
            "",
            Tone::Safe,
        ));
        // Open on a choice that changes nothing.
        let initial = if can_diff { 1 } else { choices.len() - 1 };
        let confirm = Confirm::new(
            t!("dialog.title.interrupted_save").into_owned(),
            body.clone(),
            choices,
        )
        .detail(dest_path.display().to_string())
        .selecting(initial);
        self.start_confirm_prompt(
            body,
            crate::view::prompt::PromptType::ConfirmInterruptedSave { dest_path },
            confirm,
        );
    }

    /// Whether the difference between a file and the copy an interrupted
    /// save kept for it is small enough to show: both are read whole.
    fn can_diff_interrupted_save(
        &self,
        dest_path: &std::path::Path,
        copy_path: &std::path::Path,
    ) -> bool {
        let limit = self.config.editor.large_file_threshold_bytes;
        [dest_path, copy_path].iter().all(|path| {
            self.local_filesystem
                .metadata((*path).as_host())
                .is_ok_and(|meta| meta.size <= limit)
        })
    }

    /// The user's answer to [`Editor::offer_interrupted_save`] for
    /// `dest_path`. A decision removes the copy and its metadata (or, if
    /// restoring fails, keeps them and says why) and moves on to the next
    /// copy; "diff" and "later" leave them for the "Review Interrupted Saves"
    /// command or the next session.
    pub(crate) fn handle_interrupted_save_choice(&mut self, dest_path: PathBuf, input: &str) {
        use fresh_i18n::t;

        let recovery_dir = self.dir_context.recovery_dir();
        let fs = std::sync::Arc::clone(&self.local_filesystem);
        let name = display_name(&dest_path);
        match input {
            "restore" => {
                match crate::model::buffer::save::restore_inplace_write_recovery(
                    &*fs,
                    &recovery_dir,
                    &dest_path,
                ) {
                    Ok(()) => {
                        // The workspace server sees the restored file now,
                        // not at its next poll: its word on a buffer with
                        // unsaved changes comes before this one, not after.
                        self.check_disk_now();
                        self.reload_buffers_of_restored_file(&dest_path);
                        self.set_status_message(
                            t!("interrupted_save.restored", name = &name).into_owned(),
                        );
                        self.offer_interrupted_save();
                    }
                    Err(e) => {
                        tracing::warn!("Failed to restore {}: {}", dest_path.display(), e);
                        self.set_status_message(
                            t!(
                                "interrupted_save.restore_failed",
                                name = &name,
                                error = e.to_string()
                            )
                            .into_owned(),
                        );
                    }
                }
            }
            "diff" => {
                let Some(recovery) =
                    crate::model::buffer::save::kept_inplace_write_recoveries(&*fs, &recovery_dir)
                        .into_iter()
                        .find(|recovery| recovery.dest_path == dest_path)
                else {
                    return;
                };
                // The dialog closes so the diff can be read and scrolled;
                // the copy stays until the user decides.
                self.show_interrupted_save_diff(&dest_path, &recovery.temp_path);
                self.set_status_message(t!("interrupted_save.diff_shown").into_owned());
            }
            "discard" => {
                crate::model::buffer::save::resolve_inplace_write_recovery(
                    &*fs,
                    &recovery_dir,
                    &dest_path,
                );
                self.set_status_message(
                    t!("interrupted_save.discarded", name = &name).into_owned(),
                );
                self.offer_interrupted_save();
            }
            _ => {
                let copy =
                    crate::services::recovery::InplaceWriteRecovery::scan(&*fs, &recovery_dir)
                        .into_iter()
                        .find(|(_, recovery)| recovery.dest_path == dest_path)
                        .map(|(_, recovery)| recovery.temp_path.display().to_string())
                        .unwrap_or_default();
                self.set_status_message(
                    t!("interrupted_save.later", name = &name, path = &copy).into_owned(),
                );
            }
        }
    }

    /// `path` was just overwritten from the copy an interrupted save kept,
    /// behind the back of the buffers that have it open (a session restore
    /// opens them before the dialog is answered); a large one reads the
    /// parts it never loaded from the file, at offsets that no longer hold
    /// them. Reload every one that has no unsaved changes, in every window.
    /// One that has keeps them: the file's mtime no longer matches the one
    /// recorded for it, so it counts as changed on disk, and saving it asks
    /// first.
    fn reload_buffers_of_restored_file(&mut self, path: &std::path::Path) {
        // The kept copy's metadata may name the file by another spelling
        // than the buffer does (a symlinked directory, e.g. macOS's
        // /var -> /private/var), so match on the resolved path.
        let local_fs = std::sync::Arc::clone(&self.local_filesystem);
        let resolve = |p: &std::path::Path| {
            local_fs
                .canonicalize(p.as_host())
                .unwrap_or_else(|_| HostPathBuf::from_path_buf(p.to_path_buf()))
        };
        let target = resolve(path);
        let active_window = self.active_window.clone();
        for window_id in self.window_ids_sorted() {
            self.with_window_retargeted(window_id.clone(), |editor| {
                // Restored through the local filesystem: a remote buffer
                // with the same path is another file
                let unmodified: Vec<(BufferId, std::path::PathBuf)> = editor
                    .buffers()
                    .iter()
                    .filter(|(_, state)| {
                        state.buffer.filesystem().remote_connection_info().is_none()
                            && !state.buffer.is_modified()
                    })
                    .filter_map(|(id, state)| {
                        let own = state.buffer.file_path()?;
                        (resolve(own) == target).then(|| (*id, own.to_path_buf()))
                    })
                    .collect();
                for (buffer_id, own_path) in unmodified {
                    // The active buffer's reload keeps its view where it is
                    let reloaded =
                        if window_id == active_window && buffer_id == editor.active_buffer() {
                            editor.revert_file().map(|_| ())
                        } else {
                            editor.revert_buffer_by_id(buffer_id, &own_path)
                        };
                    if let Err(e) = reloaded {
                        tracing::warn!("Failed to reload restored {}: {e}", path.display());
                    }
                }
            });
        }
    }

    /// Show, side by side, `dest_path` as it is on disk and the copy an
    /// interrupted save kept for it, in a tab of their own.
    fn show_interrupted_save_diff(
        &mut self,
        dest_path: &std::path::Path,
        copy_path: &std::path::Path,
    ) {
        use crate::model::composite_buffer::{
            CompositeLayout, DiffHunk, LineAlignment, PaneStyle, SourcePane,
        };
        use crate::primitives::text_property::TextPropertyEntry;
        use fresh_i18n::t;

        let read = |path: &std::path::Path| {
            self.local_filesystem
                .read_file(path.as_host())
                .map(|bytes| String::from_utf8_lossy(&bytes).into_owned())
        };
        let (on_disk, kept) = match (read(dest_path), read(copy_path)) {
            (Ok(on_disk), Ok(kept)) => (on_disk, kept),
            (Err(e), _) | (_, Err(e)) => {
                tracing::warn!(
                    "Can't show the interrupted save of {}: {}",
                    dest_path.display(),
                    e
                );
                return;
            }
        };
        const MODE: &str = "interrupted-save-diff";
        let on_disk_label = t!("interrupted_save.on_disk").into_owned();
        let kept_label = t!("interrupted_save.kept_copy").into_owned();
        let mut pane = |label: &str, content: &str| {
            // Shown only through the composite, not as tabs of their own.
            let window = self.active_window_mut();
            let id =
                window.create_virtual_buffer_detached(label.to_string(), MODE.to_string(), true);
            if let Some(meta) = window.buffer_metadata.get_mut(&id) {
                meta.hidden_from_tabs = true;
            }
            if let Err(e) =
                self.set_virtual_buffer_content(id, vec![TextPropertyEntry::text(content)])
            {
                tracing::warn!("Failed to fill the interrupted-save diff: {e}");
            }
            id
        };
        let old_id = pane(&on_disk_label, &on_disk);
        let new_id = pane(&kept_label, &kept);
        let sources = vec![
            SourcePane::new(old_id, on_disk_label, false).with_style(PaneStyle::old_diff()),
            SourcePane::new(new_id, kept_label, false).with_style(PaneStyle::new_diff()),
        ];
        let layout = CompositeLayout::SideBySide {
            ratios: vec![0.5, 0.5],
            show_separator: true,
        };
        let name = t!("interrupted_save.diff_tab", name = display_name(dest_path)).into_owned();
        let composite_id = self.create_composite_buffer(name, MODE.to_string(), layout, sources);

        let hunks: Vec<DiffHunk> = fresh_core::diff::compute_line_diff(&on_disk, &kept)
            .into_iter()
            .map(|h| {
                DiffHunk::new(
                    h.old_start as usize,
                    h.old_count as usize,
                    h.new_start as usize,
                    h.new_count as usize,
                )
            })
            .collect();
        let has_hunks = !hunks.is_empty();
        let alignment = LineAlignment::from_hunks(
            &hunks,
            on_disk.split_inclusive('\n').count(),
            kept.split_inclusive('\n').count(),
        );
        let window = self.active_window_mut();
        window.set_composite_alignment(composite_id, alignment);
        if has_hunks {
            if let Some(composite) = window.get_composite_mut(composite_id) {
                composite.initial_focus_hunk = Some(0);
            }
        }
        self.switch_buffer(composite_id);
    }
}

/// Which unsaved work a window takes. Whatever the scope, it takes the work
/// for the files it has open, and never for a file another window here has
/// open (that window's, on a switch to it).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum AdoptScope {
    /// A workspace restored or switched to: also its own other work, and
    /// what was last edited on its root that is no other saved workspace's.
    Workspace,
    /// The startup of a launch that restores no workspace (`--no-restore`),
    /// which stands in for all of them: all the work last edited on its root.
    Root,
    /// Only the files it has open: a file launch (`fresh FILE`) is about the
    /// files it names, and a file opened during a session takes its own.
    OpenFiles,
    /// The one entry the user picked: moved into the window, as if typed
    /// there, whosever it was.
    Picked,
}

/// A file's name, for messages about it.
fn display_name(path: &std::path::Path) -> String {
    path.file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_else(|| path.display().to_string())
}
