//! File buffers that are replicas of a workspace server's documents.
//!
//! When a window works through a workspace server (`fresh
//! --workspace-server`), every file buffer it opens is that server's
//! document of the file, held by every client of the workspace at once —
//! browsers and other editors. The buffer stays the editor's own: its
//! undo, cursors, decorations and plugins are untouched. What is shared is
//! the text, kept in step the way the server's other clients keep it:
//!
//! - The buffer records each change to its text (`TextBuffer`'s journal:
//!   every way the text changes ends in one of its few mutation methods, so
//!   no editing code knows about any of this).
//! - Each tick sends what was recorded as one `doc.edit`, made against the
//!   last version seen; one is in flight at a time, the next waits for the
//!   server's `doc.ops` naming this client, which is its acknowledgement.
//! - Another client's `doc.ops` is transformed past what this client has
//!   not had acknowledged (the server ordered it first) and applied as
//!   edits — through the path a plugin's edits take, so every split's
//!   cursors, search overlays, plugin markers and the language server
//!   follow — but not recorded for undo; the undo history is shifted past
//!   it instead.
//! - The server follows the file on disk and sends its changes as edits,
//!   so the editor's own polling is off for these buffers.
//! - Saving is the server's (`doc.save`, after every edit is sent);
//!   closing releases the document.

use std::path::Path;
use std::sync::Arc;

use crate::model::ot::{transform_seqs, Prim};
use crate::workspace_server::protocol::msg::Event;

use crate::app::window::Window;
use crate::app::Editor;
use crate::model::event::BufferId;
use crate::state::EditorState;
use crate::workspace_server::authority::SharedDocs;

/// How long a save waits for the edits before it to be acknowledged.
const FLUSH_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(10);

/// One buffer's sync with its document on the server.
pub(crate) struct DocSync {
    docs: Arc<SharedDocs>,
    doc: u64,
    /// The last version of the server's log this replica holds.
    version: u64,
    /// Sent, not yet acknowledged.
    inflight: Option<Vec<Prim>>,
    /// Made after `inflight`, not sent yet.
    pending: Vec<Prim>,
    events: tokio::sync::mpsc::UnboundedReceiver<Event>,
}

impl DocSync {
    fn settled(&self) -> bool {
        self.inflight.is_none() && self.pending.is_empty()
    }

    /// Whether the server replaces the document's text when its file
    /// changes and it has no unsaved edits (the buffer's auto-revert).
    pub(crate) fn set_auto_revert(&self, on: bool) {
        self.docs.set_auto_revert(self.doc, on);
    }
}

impl Window {
    /// Make a file buffer about to be shown a replica of the workspace
    /// server's document of `path`, when this window works through one:
    /// open it there, take its text from there when the server holds
    /// unsaved edits, and start recording the buffer's changes. A huge
    /// file (read from disk as it is viewed) is not shared.
    pub(crate) fn open_shared_doc(&self, state: &mut EditorState, path: &Path) -> Option<DocSync> {
        let docs = self.authority().shared_docs.clone()?;
        if state.buffer.is_large_file() {
            return None;
        }
        // Nor one whose text is not UTF-8 (the bytes of a file read as
        // UTF-8 that are not, kept as they are): edits travel as text.
        let len = state.buffer.len();
        if state
            .buffer
            .get_text_range_mut(0, len)
            .map_or(true, |b| std::str::from_utf8(&b).is_err())
        {
            return None;
        }
        let opened = match docs.open(path) {
            Ok(o) => o,
            Err(e) => {
                tracing::warn!("workspace server: {} is not shared: {e}", path.display());
                return None;
            }
        };
        // The server read the file as this buffer did (the same bytes): else
        // their texts differ from the start, and edits would land apart.
        if opened.text.is_none() && opened.info.len != state.buffer.len() {
            tracing::warn!(
                "workspace server: {} is not shared: read differently there",
                path.display()
            );
            docs.close(opened.info.doc, false);
            return None;
        }
        let mut version = opened.info.version;
        if let Some(text) = opened.text {
            // Another client's unsaved edits: the server's text, not the
            // file's.
            state.buffer.replace_content(&text.text);
            state.buffer.set_modified(true);
            version = text.version;
        }
        state.buffer.start_journal();
        Some(DocSync {
            docs,
            doc: opened.info.doc,
            version,
            inflight: None,
            pending: Vec::new(),
            events: opened.events,
        })
    }

    /// The buffer is closing: release its document (giving up its unsaved
    /// edits, which the user chose not to save, when no other client holds
    /// it).
    pub(crate) fn leave_shared_doc(&mut self, buffer_id: BufferId) {
        if let Some(sync) = self.shared_docs.remove(&buffer_id) {
            let discard = self
                .buffers
                .get(&buffer_id)
                .is_some_and(|s| s.buffer.is_modified());
            sync.docs.close(sync.doc, discard);
        }
    }

    /// The buffer was saved as the file at `path` (Save As): it leaves the
    /// document of the file it was, if any (whose unsaved edits it took
    /// with it), and becomes the replica of the new file's.
    pub(crate) fn move_shared_doc(&mut self, buffer_id: BufferId, path: &Path) {
        if self.authority().shared_docs.is_none() {
            return;
        }
        if let Some(old) = self.shared_docs.remove(&buffer_id) {
            old.docs.close(old.doc, true);
        }
        let Some(mut state) = self.buffers.remove(&buffer_id) else {
            return;
        };
        // What the journal holds went to the file just written.
        state.buffer.take_journal();
        let sync = self.open_shared_doc(&mut state, path);
        self.buffers.insert(buffer_id, state);
        if let Some(sync) = sync {
            let auto_revert = self
                .buffer_metadata
                .get(&buffer_id)
                .is_some_and(|m| m.auto_revert_enabled);
            sync.set_auto_revert(auto_revert);
            self.shared_docs.insert(buffer_id, sync);
        }
    }
}

impl Window {
    /// The server's document the file at `path` is open here as, if any.
    pub(crate) fn shared_doc_of_path(&self, path: &Path) -> Option<(Arc<SharedDocs>, u64)> {
        self.shared_docs.iter().find_map(|(b, sync)| {
            (self.buffers.get(b)?.buffer.file_path()? == path)
                .then(|| (sync.docs.clone(), sync.doc))
        })
    }

    /// Whether the language servers hear of buffer `buffer` from the
    /// workspace server: they are the server's (this window's manager is
    /// attached to it) and the buffer is one of its documents, which it
    /// opens, changes, saves and closes there itself.
    pub(crate) fn lsp_synced_by_server(&self, buffer: BufferId) -> bool {
        self.lsp.is_attached() && self.shared_docs.contains_key(&buffer)
    }

    /// The server's document buffer `buffer` is, if it is one.
    pub(crate) fn shared_doc_of_buffer(&self, buffer: BufferId) -> Option<(Arc<SharedDocs>, u64)> {
        self.shared_docs
            .get(&buffer)
            .map(|sync| (sync.docs.clone(), sync.doc))
    }
}

impl Editor {
    /// Keep every shared buffer in step with its document: send what was
    /// edited here, apply what was edited elsewhere. Whether anything
    /// changed on screen.
    pub(crate) fn sync_shared_docs(&mut self) -> bool {
        let mut changed = false;
        let targets: Vec<(fresh_core::WindowId, BufferId)> = self
            .windows
            .iter()
            .flat_map(|(w, win)| win.shared_docs.keys().map(move |b| (*w, *b)))
            .collect();
        // What the servers in this process did so far, to their documents'
        // followers.
        let mut pumped: Vec<Arc<SharedDocs>> = Vec::new();
        for win in self.windows.values() {
            for sync in win.shared_docs.values() {
                if !pumped.iter().any(|d| Arc::ptr_eq(d, &sync.docs)) {
                    sync.docs.pump();
                    pumped.push(sync.docs.clone());
                }
            }
        }
        for (w, b) in targets {
            changed |= self.sync_shared_doc(w, b);
        }
        changed
    }

    fn sync_shared_doc(&mut self, window: fresh_core::WindowId, buffer: BufferId) -> bool {
        let Some(win) = self.windows.get_mut(&window) else {
            return false;
        };
        // What the server did so far, delivered (a save waiting on the
        // server's acknowledgement of its edits looks here alone).
        if let Some(sync) = win.shared_docs.get(&buffer) {
            sync.docs.pump();
        }
        // What was edited here since the last tick.
        let local = win
            .buffers
            .get_mut(&buffer)
            .map(|s| s.buffer.take_journal())
            .unwrap_or_default();
        let Some(sync) = win.shared_docs.get_mut(&buffer) else {
            return false;
        };
        sync.pending.extend(local);

        // What the server sequenced since.
        let me = sync.docs.client_id();
        let mut remote: Vec<Prim> = Vec::new();
        let mut saved_elsewhere = false;
        let mut changed_on_disk = false;
        // The server read the file again (it follows the file, or a revert).
        let mut reread = false;
        while let Ok(ev) = sync.events.try_recv() {
            match ev {
                Event::DocOps(o) if o.version <= sync.version => {}
                Event::DocOps(o) if o.client == me => {
                    sync.version = o.version;
                    sync.inflight = None;
                }
                Event::DocOps(o) => {
                    // Ordered before what this client has not had
                    // acknowledged: it goes first, and ours moves past it.
                    let mut incoming = o.ops;
                    if let Some(inflight) = sync.inflight.take() {
                        let (ours, theirs) = transform_seqs(&inflight, &incoming, false);
                        sync.inflight = Some(ours);
                        incoming = theirs;
                    }
                    if !sync.pending.is_empty() {
                        let (ours, theirs) = transform_seqs(&sync.pending, &incoming, false);
                        sync.pending = ours;
                        incoming = theirs;
                    }
                    remote.extend(incoming);
                    sync.version = o.version;
                    reread |= o.client == 0;
                }
                Event::Other(v) if v.get("ev").and_then(|e| e.as_str()) == Some("doc.saved") => {
                    saved_elsewhere = true;
                }
                // The server took a change of the file it could not apply
                // (unsaved edits here, or auto-revert off).
                Event::Other(v)
                    if v.get("ev").and_then(|e| e.as_str()) == Some("doc.changed_on_disk") =>
                {
                    changed_on_disk = true;
                }
                Event::Other(v) => {
                    if let Some(ev) = v.get("ev").and_then(|e| e.as_str()) {
                        tracing::info!("workspace server: {ev} for buffer {buffer:?}");
                    }
                }
                _ => {}
            }
        }

        let changed = !remote.is_empty();
        if changed {
            self.with_window_retargeted(window, |ed| {
                for p in &remote {
                    match p {
                        Prim::Ins { pos, text } => {
                            ed.insert_text_in_buffer(buffer, *pos, text.clone(), false)
                        }
                        Prim::Del { pos, len } => {
                            ed.delete_range_in_buffer(buffer, *pos..pos + len, false)
                        }
                    }
                    if let Some(log) = ed.active_window_mut().event_logs.get_mut(&buffer) {
                        log.shift_for_external_edit(p);
                    }
                }
            });
        }

        // As the editor's own revert tells it: plugins following what is on
        // disk (the git gutter) look again.
        if changed && reread {
            let path = self
                .windows
                .get(&window)
                .and_then(|w| w.buffers.get(&buffer))
                .and_then(|s| s.buffer.file_path().map(Path::to_path_buf));
            if let Some(path) = path {
                self.plugin_manager.read().unwrap().run_hook(
                    "after_file_revert",
                    crate::services::plugins::hooks::HookArgs::AfterFileRevert {
                        buffer_id: buffer,
                        path,
                    },
                );
            }
        }

        let Some(win) = self.windows.get_mut(&window) else {
            return changed;
        };
        if changed {
            // Applying them recorded them; they are not this client's.
            if let Some(s) = win.buffers.get_mut(&buffer) {
                s.buffer.take_journal();
            }
        }
        // Said as the editor says it of a file it follows itself.
        if changed_on_disk {
            let unsaved = win
                .buffers
                .get(&buffer)
                .filter(|s| s.buffer.is_modified())
                .and_then(|s| s.buffer.file_path().map(|p| p.display().to_string()));
            if let Some(path) = unsaved {
                win.status_message = Some(format!(
                    "File {path} changed on disk (buffer has unsaved changes)"
                ));
            }
        }
        let Some(sync) = win.shared_docs.get_mut(&buffer) else {
            return changed;
        };
        // Saved by another client, with nothing of ours unsent: the buffer
        // is as the file is.
        if saved_elsewhere && sync.settled() {
            if let Some(s) = win.buffers.get_mut(&buffer) {
                s.buffer.clear_modified();
                s.buffer.mark_saved_snapshot();
            }
            if let Some(log) = win.event_logs.get_mut(&buffer) {
                log.mark_saved();
            }
        }
        // Send what is waiting, once nothing is in flight.
        if sync.inflight.is_none() && !sync.pending.is_empty() {
            let ops = std::mem::take(&mut sync.pending);
            sync.docs.edit(sync.doc, sync.version, ops.clone());
            sync.inflight = Some(ops);
        }
        changed
    }

    /// Revert the active buffer when it is a shared document: the server
    /// reads its file again and sends the change to every client as edits
    /// (so cursors, markers and undo carry through it here, too). `false`
    /// when it is not shared.
    pub(crate) fn revert_shared_doc(&mut self, buffer: BufferId) -> bool {
        let Some(sync) = self.active_window().shared_docs.get(&buffer) else {
            return false;
        };
        sync.docs.reload(sync.doc);
        // The file's text is the buffer's when the revert returns, as the
        // editor's own revert leaves it (a server in this process has
        // sent it already).
        let window = self.active_window;
        self.sync_shared_doc(window, buffer);
        true
    }

    /// Save buffer `buffer` of `window` when it is a shared document: once
    /// every edit made to it here is acknowledged, the server writes it to
    /// its file. `None` when it is not shared.
    pub(crate) fn save_shared_doc(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> Option<anyhow::Result<()>> {
        let (docs, doc) = self
            .windows
            .get(&window)?
            .shared_docs
            .get(&buffer)
            .map(|s| (s.docs.clone(), s.doc))?;
        // The buffer's format is what the save writes (the editor's
        // encoding and line-ending commands change the buffer's).
        if let Some(s) = self
            .windows
            .get(&window)
            .and_then(|w| w.buffers.get(&buffer))
        {
            if let Err(e) = docs.adopt_format(doc, s.buffer.encoding(), s.buffer.line_ending()) {
                return Some(Err(e));
            }
        }
        let deadline = std::time::Instant::now() + FLUSH_TIMEOUT;
        loop {
            self.sync_shared_doc(window, buffer);
            let settled = self
                .windows
                .get(&window)
                .and_then(|w| w.shared_docs.get(&buffer))
                .is_none_or(DocSync::settled);
            if settled {
                break;
            }
            if std::time::Instant::now() > deadline {
                return Some(Err(anyhow::anyhow!(
                    "Cannot save: the workspace server did not acknowledge the edits"
                )));
            }
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        Some(docs.save(doc).map(|_| {
            if let Some(s) = self
                .windows
                .get_mut(&window)
                .and_then(|w| w.buffers.get_mut(&buffer))
            {
                s.buffer.clear_modified();
                s.buffer.mark_saved_snapshot();
            }
        }))
    }
}
