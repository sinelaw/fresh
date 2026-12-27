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

use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;

use fresh_i18n::t;

use crate::model::ot::{rebase, Prim};
use crate::workspace_server::protocol::msg::{self, Event};

use crate::app::window::{Backing, Window};
use crate::app::Editor;
use crate::model::cursor::{AfterReread, Reread};
use crate::model::event::{BufferId, EditText};
use crate::services::authority::Machine;
use crate::state::EditorState;
use crate::workspace_server::editor_client::{holds_whole, Current, OpenedDoc, SharedDocs};
use crate::workspace_server::host::docs::HandedDoc;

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
    /// A save wrote the file this buffer reads as it is viewed: its pieces
    /// of it are elsewhere in the file now, and it takes them anew from the
    /// document once nothing of its own is unacknowledged.
    stale_view: bool,
}

/// The documents of a window's files on their way to its next connection:
/// [`Editor::hand_over_documents`] takes them from the one it is on, and
/// [`Window::take_up_documents`] gives them to the new one.
#[derive(Default)]
pub(crate) struct HandedDocs(HashMap<BufferId, HandedDoc>);

/// What the status line says of a file that can only be read.
pub(crate) fn read_only_because(name: &str, reason: &str) -> String {
    t!("buffer.read_only_because", name = name, reason = reason).to_string()
}

impl DocSync {
    fn settled(&self) -> bool {
        self.inflight.is_none() && self.pending.is_empty()
    }

    /// The version of the server's log this replica holds every edit of,
    /// while none of its own is unacknowledged: then its text is the
    /// document's at that version.
    #[cfg(test)]
    pub(crate) fn settled_at(&self) -> Option<u64> {
        self.settled().then_some(self.version)
    }

    /// Whether the server replaces the document's text when its file
    /// changes and it has no unsaved edits (the buffer's auto-revert).
    pub(crate) fn set_auto_revert(&self, on: bool) {
        self.docs.set_auto_revert(self.doc, on);
    }
}

/// The buffer of the file at `path` built from its document as the server
/// has it (`info`, `current`), and the version it is of: the server's text,
/// or for a large file it reads as it is viewed, the piece of the file it
/// read and its unsaved changes to it. Never from a read of the file of the
/// editor's own, which could find other bytes there than the server did —
/// one still being written, as the git log's diff of a commit is while
/// `git show` streams it, or one changed in between — and edits would then
/// land where the document holds other text. Its format is the document's.
///
/// NOTE: a file the server holds whole has its text sent to the editor on
/// every open. For a server in this process that is no I/O, but the text
/// is still copied through the calls' JSON values, which costs more than
/// a plain read of the file; for a remote one it is the file's size over
/// the wire, which the editor's own read through the server cost before
/// as well.
fn document_buffer(
    info: &msg::DocInfo,
    current: Current,
    path: &Path,
    large_file_threshold: usize,
    fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync>,
) -> (crate::model::buffer::Buffer, u64) {
    use crate::model::buffer::{Buffer, DocumentContent, DocumentImage};
    use crate::workspace_server::host::docs::{encoding_named, line_ending_named};
    let (content, changes, version) = match current {
        Current::Text(text) => (
            DocumentContent::Text(text.text.into_bytes()),
            None,
            text.version,
        ),
        Current::Changes(at, changes) => {
            // The file as the server read it: the document now, less what
            // the changes made of it.
            let added: usize = changes.iter().map(|c| c.content.len()).sum();
            let replaced: usize = changes.iter().map(|c| c.original_len).sum();
            let len = (info.len + replaced).saturating_sub(added);
            (DocumentContent::File { len }, Some(changes), at)
        }
        Current::File(at) => (DocumentContent::File { len: info.len }, None, at),
    };
    let held_whole = matches!(content, DocumentContent::Text(_));
    let image = DocumentImage {
        path: path.to_path_buf(),
        content,
        encoding: encoding_named(&info.encoding).unwrap_or_default(),
        line_ending: line_ending_named(&info.line_ending).unwrap_or_default(),
        line_endings_normalized: info.line_endings_normalized,
        binary: info.binary,
        large: info.large,
    };
    let mut buffer = Buffer::from_document(image, large_file_threshold, fs);
    if let Some(changes) = changes {
        // Unsaved changes to a large file (another client's, or restored
        // from recovery), replayed over the piece of it, as recovery does.
        crate::services::recovery::fill(
            &mut buffer,
            crate::services::recovery::Content::Chunks(changes),
        );
    } else if held_whole && info.modified {
        // Unsaved edits the server holds: the text is not the file's.
        buffer.set_modified(true);
    }
    (buffer, version)
}

impl Window {
    /// The buffer of the file at `path`, built from the workspace server's
    /// document of it (see [`document_buffer`]), and its sync with that
    /// document, recording its changes from now on. None in a window not on
    /// a server yet (a remote session's placeholder); an error when the
    /// server cannot open it — [`crate::model::buffer::LargeFileEncodingConfirmation`]
    /// for a large file read only whole, in its encoding, unless
    /// `full_load` (the user agreed).
    pub(crate) fn open_file_document(
        &self,
        path: &Path,
        full_load: bool,
    ) -> anyhow::Result<Option<(crate::model::buffer::Buffer, DocSync)>> {
        let Some(docs) = self.authority().shared_docs.clone() else {
            return Ok(None);
        };
        let OpenedDoc {
            info,
            text,
            changes,
            events,
        } = docs.open(path, full_load)?;
        let current = match (text, changes) {
            (Some(text), _) => Current::Text(text),
            (None, Some((at, changes))) => Current::Changes(at, changes),
            (None, None) => Current::File(info.version),
        };
        let (mut buffer, version) = document_buffer(
            &info,
            current,
            path,
            self.resources.config.editor.large_file_threshold_bytes as usize,
            Arc::clone(&self.authority().filesystem),
        );
        buffer.start_journal();
        Ok(Some((
            buffer,
            DocSync {
                docs,
                doc: info.doc,
                version,
                inflight: None,
                pending: Vec::new(),
                events,
                stale_view: false,
            },
        )))
    }

    /// The buffer is closing: release its document (giving up its unsaved
    /// edits, which the user chose not to save, when no other client holds
    /// it).
    pub(crate) fn leave_shared_doc(&mut self, buffer_id: BufferId) {
        if let Some(sync) = self.buffers.take_doc(&buffer_id) {
            let discard = self
                .buffers
                .get(&buffer_id)
                .is_some_and(|s| s.buffer.is_modified());
            sync.docs.close(sync.doc, discard);
        }
    }

    /// Buffer `buffer`, a replica of an untitled document, is an untitled
    /// buffer of the editor's own again, which keeps its text; it becomes a
    /// document anew as it is saved.
    fn leave_untitled_doc(&mut self, buffer: BufferId) {
        let Some(sync) = self.buffers.take_doc(&buffer) else {
            return;
        };
        sync.docs.close(sync.doc, true);
        if let Some(state) = self.buffers.get_mut(&buffer) {
            let unsaved = state.buffer.is_modified();
            state.buffer.set_recovery_pending(unsaved);
        }
    }

    /// Give up every shared buffer's unsaved edits, which the user chose to
    /// throw away (a quit's Discard): their documents are let go with them,
    /// so the server keeps none of it, unless another client still holds
    /// the document — then the edits are that client's too, and stay.
    pub(crate) fn discard_shared_docs(&mut self) {
        for (_, sync) in self.buffers.take_docs() {
            sync.docs.close(sync.doc, true);
        }
    }

    /// Make buffer `buffer`, a new empty one, a replica of untitled document
    /// `n` of the workspace server, which holds unsaved text no client shows
    /// ([`SharedDocs::unshown`]): it takes the document's text, unsaved.
    pub(crate) fn join_shared_untitled(&mut self, buffer: BufferId, n: u64) -> anyhow::Result<()> {
        let docs = self
            .authority()
            .shared_docs
            .clone()
            .ok_or_else(|| anyhow::anyhow!("not connected to the workspace"))?;
        let opened = docs.join_untitled(n)?;
        let Some(state) = self.buffers.get_mut(&buffer) else {
            docs.close(opened.info.doc, false);
            anyhow::bail!("the buffer is gone");
        };
        let mut version = opened.info.version;
        if let Some(text) = opened.text {
            state.buffer.replace_content_bytes(&text.text);
            version = text.version;
        }
        state.buffer.set_modified(true);
        // Wholesale replacement, never described as edit damage.
        state.wrap_indices.damage_all();
        state.buffer.start_journal();
        if let Some(log) = self.event_logs.get_mut(&buffer) {
            log.clear_saved_position();
        }
        self.buffers.set_doc(
            buffer,
            DocSync {
                docs,
                doc: opened.info.doc,
                version,
                inflight: None,
                pending: Vec::new(),
                events: opened.events,
                stale_view: false,
            },
        );
        Ok(())
    }
}

impl Window {
    /// Whether buffer `buffer` is of a file, and of no document of the
    /// workspace server's, which alone writes files.
    pub(crate) fn is_file_without_document(&self, buffer: BufferId) -> bool {
        !self.buffers.docs().contains_key(&buffer)
            && self.file_buffers(true).any(|(b, _)| b == buffer)
    }

    /// Whether buffer `buffer` takes its file's changes when it has no
    /// unsaved edits.
    fn auto_reverts(&self, buffer: BufferId) -> bool {
        self.buffer_metadata
            .get(&buffer)
            .is_some_and(|m| m.auto_revert_enabled)
    }

    /// The window is on another connection ([`Self::set_connection`]), and
    /// was on one to the machine `left`: it takes up the documents `handed`
    /// over for it, as they are.
    ///
    /// A file whose document stayed behind keeps its text, read-only: nothing
    /// here could save it. With nothing unsaved, one of this connection's
    /// machine is opened again ([`Self::pending_content_load`]), whichever
    /// change of connection left it.
    pub(crate) fn take_up_documents(&mut self, handed: HandedDocs, left: &Machine) {
        let docs = self.authority().shared_docs.clone();
        let fs = Arc::clone(&self.authority().filesystem);
        let mut handed = handed.0;
        for (buffer, old) in self.buffers.take_docs() {
            let Some(state) = self.buffers.get_mut(&buffer) else {
                continue;
            };
            let taken = docs
                .as_ref()
                .zip(handed.remove(&buffer))
                .map(|(docs, doc)| (docs, docs.take_up(doc)));
            if let Some((docs, Ok((info, events)))) = taken {
                state.buffer.set_filesystem(Arc::clone(&fs));
                let sync = DocSync {
                    docs: Arc::clone(docs),
                    doc: info.doc,
                    version: info.version,
                    inflight: None,
                    pending: Vec::new(),
                    events,
                    stale_view: old.stale_view,
                };
                sync.set_auto_revert(self.auto_reverts(buffer));
                self.buffers.set_doc(buffer, sync);
                continue;
            }
            let Some(path) = state.buffer.file_path().map(Path::to_path_buf) else {
                continue;
            };
            self.buffers.leave_behind(buffer, left.clone());
            self.mark_buffer_read_only(buffer, true);
            if !self.reopens_here(buffer) {
                self.status_message = Some(read_only_because(
                    &path.display().to_string(),
                    &self.why_no_document(buffer),
                ));
            }
        }
        let reopened: Vec<_> = self
            .buffers
            .left_behind()
            .keys()
            .filter(|b| self.reopens_here(**b))
            .filter_map(|b| Some((*b, self.buffers.get(b)?.buffer.file_path()?.to_path_buf())))
            .collect();
        self.pending_content_load.extend(reopened);
    }

    /// Whether the left-behind file `buffer` is opened again by itself: it
    /// is of this connection's machine, with nothing unsaved.
    fn reopens_here(&self, buffer: BufferId) -> bool {
        let here = self.authority();
        here.shared_docs.is_some()
            && self.buffers.left_behind().get(&buffer) == Some(&here.host.machine())
            && (self.buffers.get(&buffer)).is_some_and(|s| !s.buffer.is_modified())
    }

    /// Why buffer `buffer`, a file with no document, can only be read.
    pub(crate) fn why_no_document(&self, buffer: BufferId) -> String {
        match self.buffers.left_behind().get(&buffer) {
            Some(machine) if *machine != self.authority().host.machine() => {
                t!("buffer.on_other_machine", host = machine.to_string()).to_string()
            }
            _ => t!("buffer.no_document").to_string(),
        }
    }

    /// The server's document the file at `path` is open here as, if any.
    pub(crate) fn shared_doc_of_path(&self, path: &Path) -> Option<(Arc<SharedDocs>, u64)> {
        self.buffers.docs().iter().find_map(|(b, sync)| {
            (self.buffers.get(b)?.buffer.file_path()? == path)
                .then(|| (sync.docs.clone(), sync.doc))
        })
    }

    /// Whether the language servers hear of buffer `buffer` from the
    /// workspace server: they are the server's (this window's manager is
    /// attached to it) and the buffer is one of its documents, which it
    /// opens, changes, saves and closes there itself.
    pub(crate) fn lsp_synced_by_server(&self, buffer: BufferId) -> bool {
        self.lsp.is_attached() && self.buffers.docs().contains_key(&buffer)
    }

    /// This window's buffer of the server's document `doc`, if it has one.
    pub(crate) fn buffer_of_shared_doc(&self, doc: u64) -> Option<BufferId> {
        self.buffers
            .docs()
            .iter()
            .find_map(|(b, sync)| (sync.doc == doc).then_some(*b))
    }

    /// The server's document buffer `buffer` is, if it is one.
    pub(crate) fn shared_doc_of_buffer(&self, buffer: BufferId) -> Option<(Arc<SharedDocs>, u64)> {
        self.buffers
            .docs()
            .get(&buffer)
            .map(|sync| (sync.docs.clone(), sync.doc))
    }

    /// The workspace servers this window is a client of: its workspace's,
    /// and those of the documents open here, one with none open among
    /// them. A server may come more than once.
    pub(crate) fn workspace_clients(&self) -> impl Iterator<Item = &Arc<SharedDocs>> {
        self.authority()
            .shared_docs
            .iter()
            .chain(self.buffers.docs().values().map(|sync| &sync.docs))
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
            .flat_map(|(w, win)| win.buffers.docs().keys().map(move |b| (w.clone(), *b)))
            .collect();
        // What the servers in this process did so far, to their documents'
        // followers: every window's client, one with no document open among
        // them (its events would otherwise pile up unread).
        let mut pumped: Vec<Arc<SharedDocs>> = Vec::new();
        for win in self.windows.values() {
            for docs in win.workspace_clients() {
                if !pumped.iter().any(|d| Arc::ptr_eq(d, docs)) {
                    // This editor paces its servers' looks at their files
                    // (`poll_file_changes`), from its first run with each.
                    docs.pace_disk();
                    docs.pump();
                    pumped.push(Arc::clone(docs));
                }
            }
        }
        for (w, b) in targets {
            changed |= self.sync_shared_doc(w, b);
        }
        changed
    }

    /// Have the workspace server of window `window` write its documents'
    /// unsaved text to the recovery store now — every edit made here sent
    /// and acknowledged first, so what it keeps is what this window shows.
    /// The editor's recovery clock paces the server's from then on. Returns
    /// whether the documents' recovery is in the server's hands.
    pub(crate) fn write_shared_recovery(&mut self, window: fresh_core::WindowId) -> bool {
        let Some(docs) = self
            .windows
            .get(&window)
            .and_then(|w| w.authority().shared_docs.clone())
        else {
            return false;
        };
        if !self.settle_shared_docs(window) {
            tracing::warn!(
                "Recovery not written: the workspace server did not acknowledge the edits"
            );
            return false;
        }
        docs.write_recovery();
        true
    }

    /// Take the documents of window `window`'s files from the workspace it is
    /// on, for it to go on with them on `next`: those of the machine `next`
    /// reaches, as they are, their unsaved text with them.
    ///
    /// Another machine's stay: the same path there is another file, and must
    /// never be saved over. Every edit made here is theirs before the window
    /// leaves, so their unsaved text is kept where they are.
    pub(crate) fn hand_over_documents(
        &mut self,
        window: &fresh_core::WindowId,
        next: &crate::services::authority::Connection,
    ) -> HandedDocs {
        let mut handed = HandedDocs::default();
        if !self.settle_shared_docs(window.clone()) {
            tracing::warn!("Files left behind: the workspace server did not acknowledge the edits");
        }
        let Some(w) = self.windows.get_mut(window) else {
            return handed;
        };
        let same_machine = w.authority().host.machine() == next.authority.host.machine();
        let held: Vec<BufferId> = w.buffers.docs().keys().copied().collect();
        for buffer in held {
            let is_file = w
                .buffers
                .get(&buffer)
                .is_some_and(|s| s.buffer.file_path().is_some());
            if !is_file {
                w.leave_untitled_doc(buffer);
                continue;
            }
            let doc = w
                .buffers
                .docs()
                .get(&buffer)
                .filter(|sync| same_machine && sync.settled())
                .and_then(|sync| sync.docs.hand_over(sync.doc, sync.version));
            if let Some(doc) = doc {
                handed.0.insert(buffer, doc);
            }
        }
        handed
    }

    /// Send every edit window `window`'s shared buffers hold and wait until
    /// the server acknowledged them, so what it has is what this window
    /// shows. False when it did not in time.
    pub(crate) fn settle_shared_docs(&mut self, window: fresh_core::WindowId) -> bool {
        let buffers: Vec<BufferId> = self
            .windows
            .get(&window)
            .map(|w| w.buffers.docs().keys().copied().collect())
            .unwrap_or_default();
        let deadline = std::time::Instant::now() + FLUSH_TIMEOUT;
        loop {
            for b in &buffers {
                self.sync_shared_doc(window.clone(), *b);
            }
            let settled = self
                .windows
                .get(&window)
                .is_none_or(|w| w.buffers.docs().values().all(DocSync::settled));
            if settled {
                return true;
            }
            if std::time::Instant::now() > deadline {
                return false;
            }
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
    }

    pub(crate) fn sync_shared_doc(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> bool {
        let Some(win) = self.windows.get_mut(&window) else {
            return false;
        };
        // What the server did so far, delivered (a save waiting on the
        // server's acknowledgement of its edits looks here alone).
        if let Some(sync) = win.buffers.docs().get(&buffer) {
            sync.docs.pump();
        }
        // What was edited here since the last tick.
        let local = win
            .buffers
            .get_mut(&buffer)
            .map(|s| s.buffer.take_journal())
            .unwrap_or_default();
        let Some(sync) = win.buffers.doc_mut(&buffer) else {
            return false;
        };
        sync.pending.extend(local);
        // The server refused an edit of ours: this buffer holds edits the
        // document never will (and waits for an acknowledgement that never
        // comes). It starts again from the document as the server has it.
        let refused = sync.docs.take_refusal(sync.doc);

        // What the server sequenced since.
        let me = sync.docs.client_id();
        let mut remote: Vec<Prim> = Vec::new();
        let mut saved_elsewhere = false;
        let mut changed_on_disk = false;
        // The server read the file again (it follows the file, or a revert).
        let mut reread = false;
        // The server read a huge file again into a new document log: the
        // buffer reads it again too, from that log's version on.
        let mut reloaded = false;
        // The document's format, when it changed.
        let mut format: Option<msg::DocInfo> = None;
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
                    let ours = sync.inflight.iter_mut().chain([&mut sync.pending]);
                    remote.extend(rebase(ours, o.ops));
                    sync.version = o.version;
                    reread |= o.client == 0;
                }
                Event::Other(v) if v.get("ev").and_then(|e| e.as_str()) == Some("doc.saved") => {
                    saved_elsewhere = true;
                    // A large file read as it is viewed, written anew: by
                    // another client's save (this one's own takes its new
                    // view as it saves), or its own (taken again, alike).
                    let lazy = v
                        .get("info")
                        .and_then(|i| serde_json::from_value::<msg::DocInfo>(i.clone()).ok())
                        .is_some_and(|info| !holds_whole(&info));
                    sync.stale_view |= lazy;
                }
                // Its line ending, encoding or language changed (a client's
                // `doc.set`, this one's included).
                Event::Other(v) if v.get("ev").and_then(|e| e.as_str()) == Some("doc.info") => {
                    if let Some(info) = v
                        .get("info")
                        .and_then(|i| serde_json::from_value::<msg::DocInfo>(i.clone()).ok())
                    {
                        format = Some(info);
                    }
                }
                Event::Other(v) if v.get("ev").and_then(|e| e.as_str()) == Some("doc.reloaded") => {
                    // What came before it, and what was not sequenced, was
                    // of the old log.
                    if let Some(version) = v.pointer("/info/version").and_then(|n| n.as_u64()) {
                        sync.version = version;
                    }
                    sync.inflight = None;
                    sync.pending.clear();
                    remote.clear();
                    reloaded = true;
                    reread = true;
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

        if let Some(info) = format {
            self.follow_doc_format(window.clone(), buffer, &info);
        }
        if refused.is_some() || reloaded {
            // The buffer starts again from the document as the server has it
            // now (`restart_from_server`): every edit drained here, the ones
            // after a reload included, is in it already.
            remote.clear();
        }
        // A read of the file leaves the cursors where they were (clamped to
        // the new text), but for a lone cursor at the end of a text that grew
        // there, which follows it (`CursorsBeforeReread`): each split's, as
        // they are before anything of it is applied (a restart below reads it
        // too). Another client's edit moves them along instead.
        let kept: Vec<(
            crate::model::event::LeafId,
            crate::model::cursor::CursorsBeforeReread,
        )> = match self.windows.get(&window) {
            Some(w) if reread || refused.is_some() => {
                let len = w.buffers.get(&buffer).map_or(0, |s| s.buffer.len());
                w.split_view_states()
                    .iter()
                    .filter_map(|(id, vs)| {
                        vs.buffer_state(buffer)
                            .map(|bs| (*id, bs.cursors.before_reread(len)))
                    })
                    .collect()
            }
            _ => Vec::new(),
        };
        let restarted = match refused {
            None => false,
            Some(why) => {
                let name = self
                    .windows
                    .get(&window)
                    .and_then(|w| w.buffers.get(&buffer))
                    .and_then(|s| s.buffer.file_path().map(|p| p.display().to_string()))
                    .unwrap_or_else(|| "the buffer".to_string());
                let said = match self.restart_from_server(window.clone(), buffer) {
                    Ok(()) => format!("{name}: the server refused an edit ({why}); reloaded"),
                    Err(e) => format!(
                        "{name}: the server refused an edit ({why}); and could not reload it: {e:#}"
                    ),
                };
                if let Some(w) = self.windows.get_mut(&window) {
                    w.status_message = Some(said);
                }
                true
            }
        };
        if reloaded && !restarted {
            if let Err(e) = self.reread_buffer(window.clone(), buffer) {
                tracing::warn!("buffer {buffer:?}: not read again: {e:#}");
                if let Some(s) = self
                    .windows
                    .get_mut(&window)
                    .and_then(|w| w.buffers.get_mut(&buffer))
                {
                    s.editing_disabled = true;
                }
            }
        }
        let changed = reloaded || restarted || !remote.is_empty();
        if changed {
            self.with_window_retargeted(window.clone(), |ed| {
                // The server's edits are the least that make the file's text:
                // only insertions at the end each time leave all that was
                // there at its start. Read whole, it is not known.
                let mut grown = !reloaded && !restarted;
                for p in &remote {
                    let end = ed.buffers().get(&buffer).map_or(0, |s| s.buffer.len());
                    grown &= matches!(p, Prim::Ins { pos, .. } if *pos == end);
                    match p {
                        Prim::Ins { pos, text } => ed.insert_text_in_buffer(
                            buffer,
                            *pos,
                            EditText::from_bytes(text.to_vec()),
                            false,
                        ),
                        Prim::Del { pos, len } => {
                            ed.delete_range_in_buffer(buffer, *pos..pos + len, false)
                        }
                    }
                    if let Some(log) = ed.active_window_mut().event_logs.get_mut(&buffer) {
                        log.shift_for_external_edit(p);
                    }
                }
                let len = ed.buffers().get(&buffer).map_or(0, |s| s.buffer.len());
                let read = if grown {
                    Reread::Grown { len }
                } else {
                    Reread::Rewritten { len }
                };
                for (id, before) in kept {
                    let set = |ed: &mut Editor, cursors| {
                        if let Some(bs) = ed
                            .active_window_mut()
                            .split_view_states_mut()
                            .get_mut(&id)
                            .and_then(|vs| vs.buffer_state_mut(buffer))
                        {
                            bs.cursors = cursors;
                        }
                    };
                    match before.after(read) {
                        AfterReread::Stay(cursors) => set(ed, cursors),
                        AfterReread::FollowsEnd(cursors) => {
                            set(ed, cursors);
                            ed.active_window_mut().buffers.with_buffer_and_split(
                                buffer,
                                id,
                                |state, view| {
                                    view.ensure_cursor_visible(
                                        &mut state.buffer,
                                        &state.marker_list,
                                    )
                                },
                            );
                        }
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
        // Saved by another client, with nothing of ours unsent: the buffer
        // is as the file is.
        let settled = win
            .buffers
            .docs()
            .get(&buffer)
            .is_some_and(DocSync::settled);
        if saved_elsewhere && settled {
            if let Some(s) = win.buffers.get_mut(&buffer) {
                s.buffer.clear_modified();
                s.buffer.mark_saved_snapshot();
            }
            if let Some(log) = win.event_logs.get_mut(&buffer) {
                log.mark_saved();
            }
        }
        let Some(sync) = win.buffers.doc_mut(&buffer) else {
            return changed;
        };
        // Its view of a file written anew, taken again while its text is
        // the document's.
        let new_view = sync.stale_view && sync.settled();
        if new_view {
            sync.stale_view = false;
        }
        // Send what is waiting, once nothing is in flight.
        if sync.inflight.is_none() && !sync.pending.is_empty() {
            let ops = std::mem::take(&mut sync.pending);
            sync.docs.edit(sync.doc, sync.version, ops.clone());
            sync.inflight = Some(ops);
        }
        if new_view {
            if let Err(e) = self.take_view_anew(window.clone(), buffer) {
                tracing::warn!("buffer {buffer:?}: its view of its file not taken anew: {e:#}");
                if let Some(s) = self
                    .windows
                    .get_mut(&window)
                    .and_then(|w| w.buffers.get_mut(&buffer))
                {
                    s.editing_disabled = true;
                }
            }
        }
        changed || new_view
    }

    /// Buffer `buffer` of `window`, a file read as it is viewed, takes its
    /// view of the file anew from the document: a save wrote the file, so
    /// the pieces it read are elsewhere in it now. It has nothing
    /// unacknowledged, so its text is the document's at its version, and
    /// its cursors and undo history stay; a document that moved on since,
    /// it starts again from ([`Self::restart_from_server`]).
    fn take_view_anew(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<()> {
        let (shared, doc, version) = {
            let sync = self
                .windows
                .get(&window)
                .and_then(|w| w.buffers.docs().get(&buffer))
                .ok_or_else(|| anyhow::anyhow!("not one of the workspace's documents"))?;
            (Arc::clone(&sync.docs), sync.doc, sync.version)
        };
        let (info, current) = shared.current(doc)?;
        if info.version != version {
            return self.restart_from_server(window, buffer);
        }
        let threshold = self.config.editor.large_file_threshold_bytes as usize;
        let state = self
            .windows
            .get_mut(&window)
            .and_then(|w| w.buffers.get_mut(&buffer))
            .ok_or_else(|| anyhow::anyhow!("the buffer is gone"))?;
        let path = state
            .buffer
            .file_path()
            .map(Path::to_path_buf)
            .ok_or_else(|| anyhow::anyhow!("the buffer has no file"))?;
        let fs = Arc::clone(state.buffer.filesystem());
        let (mut fresh, _) = document_buffer(&info, current, &path, threshold, fs);
        fresh.start_journal();
        fresh.set_modified(info.modified);
        state.buffer = fresh;
        Ok(())
    }

    /// Buffer `buffer` of `window` reads its file again: a workspace
    /// document's from the document as the server has it now (a huge file,
    /// which the server read into a new document log), a file of the
    /// editor's own that is no workspace document (its log) through its own
    /// filesystem. Its undo history is of the old text.
    pub(crate) fn reread_buffer(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<()> {
        if self
            .windows
            .get(&window)
            .is_some_and(|w| w.buffers.docs().contains_key(&buffer))
        {
            return self.restart_from_server(window, buffer);
        }
        let threshold = self.config.editor.large_file_threshold_bytes as usize;
        let w = self
            .windows
            .get_mut(&window)
            .ok_or_else(|| anyhow::anyhow!("the window is gone"))?;
        let state = w
            .buffers
            .get_mut(&buffer)
            .ok_or_else(|| anyhow::anyhow!("the buffer is gone"))?;
        let path = state
            .buffer
            .file_path()
            .map(Path::to_path_buf)
            .ok_or_else(|| anyhow::anyhow!("the buffer has no file"))?;
        let fs = Arc::clone(state.buffer.filesystem());
        state.buffer =
            crate::model::buffer::Buffer::load_from_file_for_editing(&path, threshold, fs)?;
        state.highlighter.invalidate_all();
        if let Some(log) = w.event_logs.get_mut(&buffer) {
            *log = crate::model::event::EventLog::new();
        }
        Ok(())
    }

    /// Buffer `buffer` of `window` takes its document's text as the server
    /// has it, and its version: what it sent and did not have acknowledged,
    /// and what it has not sent, are dropped. Its undo history is of the old
    /// text.
    fn restart_from_server(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<()> {
        fn docs(w: &mut Window, buffer: BufferId) -> anyhow::Result<&mut DocSync> {
            w.buffers
                .doc_mut(&buffer)
                .ok_or_else(|| anyhow::anyhow!("not one of the workspace's documents"))
        }
        fn win(ed: &mut Editor, window: fresh_core::WindowId) -> anyhow::Result<&mut Window> {
            ed.windows
                .get_mut(&window)
                .ok_or_else(|| anyhow::anyhow!("the window is gone"))
        }
        let (shared, doc) = {
            let sync = docs(win(self, window.clone())?, buffer)?;
            sync.inflight = None;
            sync.pending.clear();
            (Arc::clone(&sync.docs), sync.doc)
        };
        let (info, current) = shared.current(doc)?;
        // Built again from the document as the server has it now, as an
        // open builds it, its format included: a reload can read a file whole
        // that was read as it is viewed before, or in another encoding.
        let threshold = self.config.editor.large_file_threshold_bytes as usize;
        let w = win(self, window.clone())?;
        let state = w
            .buffers
            .get_mut(&buffer)
            .ok_or_else(|| anyhow::anyhow!("the buffer is gone"))?;
        let path = state
            .buffer
            .file_path()
            .map(Path::to_path_buf)
            .ok_or_else(|| anyhow::anyhow!("the buffer has no file"))?;
        let fs = Arc::clone(state.buffer.filesystem());
        let (mut fresh, version) = document_buffer(&info, current, &path, threshold, fs);
        fresh.start_journal();
        state.buffer = fresh;
        state.highlighter.invalidate_all();
        if let Some(log) = w.event_logs.get_mut(&buffer) {
            *log = crate::model::event::EventLog::new();
        }
        let w = win(self, window)?;
        if let Some(state) = w.buffers.get_mut(&buffer) {
            // Not this client's edits: nothing to send.
            state.buffer.take_journal();
            state.buffer.set_modified(info.modified);
        }
        docs(w, buffer)?.version = version;
        Ok(())
    }

    /// Read buffer `buffer` of the active window's file again in
    /// `encoding`: the workspace server reads it, for every client.
    pub(crate) fn reload_shared_doc_in(
        &mut self,
        buffer: BufferId,
        encoding: crate::model::buffer::Encoding,
    ) -> anyhow::Result<()> {
        let (docs, doc) = self
            .active_window()
            .shared_doc_of_buffer(buffer)
            .ok_or_else(|| anyhow::anyhow!("not one of the workspace's documents"))?;
        docs.reload_in(doc, encoding.display_name())?;
        let window = self.active_window.clone();
        self.sync_shared_doc(window, buffer);
        // What the next save writes the text in.
        if let Some(s) = self.buffers_mut().get_mut(&buffer) {
            s.buffer.set_default_encoding(encoding);
        }
        Ok(())
    }

    /// Revert the active buffer when it is a shared document: the server
    /// reads its file again and sends the change to every client as edits
    /// (so cursors, markers and undo carry through it here, too). `false`
    /// when it is not shared.
    pub(crate) fn revert_shared_doc(&mut self, buffer: BufferId) -> bool {
        let Some(sync) = self.active_window().buffers.docs().get(&buffer) else {
            return false;
        };
        sync.docs.reload(sync.doc);
        // The file's text is the buffer's when the revert returns, as the
        // editor's own revert leaves it (a server in this process has
        // sent it already).
        let window = self.active_window.clone();
        self.sync_shared_doc(window, buffer);
        true
    }

    /// Have the workspace servers of the active window's documents look at
    /// their files now, and apply what they find.
    pub fn check_disk_now(&mut self) {
        self.sync_shared_docs();
        let mut servers: Vec<Arc<SharedDocs>> = Vec::new();
        for sync in self.active_window().buffers.docs().values() {
            if !servers.iter().any(|d| Arc::ptr_eq(d, &sync.docs)) {
                servers.push(sync.docs.clone());
            }
        }
        for docs in servers {
            docs.check_disk_blocking();
        }
        self.sync_shared_docs();
    }

    /// The editor itself wrote the file at `path` (an on-save action): the
    /// workspace server's document of it takes the file as it is now as
    /// saved, not as someone else's change.
    pub(crate) fn own_write(&mut self, path: &Path) {
        if let Some((docs, doc)) = self.active_window().shared_doc_of_path(path) {
            docs.saved_externally(doc);
        }
    }

    /// Have the workspace server write buffer `buffer` of `window` to its
    /// file, once every edit made to it here is acknowledged.
    pub(crate) fn save_shared_doc(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<()> {
        let path = self
            .windows
            .get(&window)
            .and_then(|w| w.buffers.get(&buffer))
            .and_then(|s| s.buffer.file_path().map(Path::to_path_buf))
            .ok_or_else(|| anyhow::anyhow!("Cannot save: the buffer has no file"))?;
        let (docs, doc) = self.settle_shared_doc(window.clone(), buffer)?;
        self.saved_by_server(window, buffer, &path, || docs.save(doc).map(|_| ()))
    }

    /// Have the workspace server write buffer `buffer` of `window` to the
    /// file at `path` (Save As), which the buffer is of from then on. A
    /// buffer with no file becomes a new document of the server's first.
    pub(crate) fn save_shared_doc_as(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
        path: &Path,
    ) -> anyhow::Result<()> {
        let own = self
            .windows
            .get(&window)
            .and_then(|w| w.buffers.get(&buffer))
            .and_then(|s| s.buffer.file_path())
            == Some(path);
        if own {
            return self.save_shared_doc(window, buffer);
        }
        self.share_new_doc(window.clone(), buffer)?;
        let (docs, doc) = self.settle_shared_doc(window.clone(), buffer)?;
        self.saved_by_server(window, buffer, path, || docs.save_as(doc, path).map(|_| ()))
    }

    /// Buffer `buffer` of `window`, which has no document of the server's
    /// (an untitled buffer), becomes a new one holding its text.
    fn share_new_doc(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<()> {
        let w = self
            .windows
            .get_mut(&window)
            .ok_or_else(|| anyhow::anyhow!("Cannot save: the window is gone"))?;
        if w.buffers.docs().contains_key(&buffer) {
            return Ok(());
        }
        let docs = w
            .authority()
            .shared_docs
            .clone()
            .ok_or_else(|| anyhow::anyhow!("Cannot save: not connected to the workspace"))?;
        let state = w
            .buffers
            .get_mut(&buffer)
            .ok_or_else(|| anyhow::anyhow!("Cannot save: the buffer is gone"))?;
        let opened = docs.create()?;
        let len = state.buffer.len();
        let text = state
            .buffer
            .get_text_range_mut(0, len)
            .map_err(|e| anyhow::anyhow!("Cannot save: {e}"))?;
        state.buffer.start_journal();
        w.buffers.set_doc(
            buffer,
            DocSync {
                docs,
                doc: opened.info.doc,
                version: opened.info.version,
                inflight: None,
                pending: if text.is_empty() {
                    Vec::new()
                } else {
                    vec![Prim::Ins {
                        pos: 0,
                        text: text.into(),
                    }]
                },
                events: opened.events,
                stale_view: false,
            },
        );
        Ok(())
    }

    /// Change the document of the active window's buffer `buffer`
    /// (`doc.set`: its line ending, encoding or language), as the editor's
    /// commands change the buffer: the server's document is what every
    /// client shows and a save writes. A buffer of no document has only
    /// itself to change.
    pub(crate) fn set_doc_format(
        &mut self,
        buffer: BufferId,
        set: impl FnOnce(u64) -> msg::DocSet,
    ) {
        let Some((docs, doc)) = self.active_window().shared_doc_of_buffer(buffer) else {
            return;
        };
        if let Err(e) = docs.set(set(doc)) {
            self.set_status_message(format!("The workspace server did not take it: {e:#}"));
        }
    }

    /// Buffer `buffer` of `window` as document `info` now is: its line
    /// ending, encoding and language, when another client (or this one)
    /// changed them.
    fn follow_doc_format(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
        info: &msg::DocInfo,
    ) {
        use crate::primitives::detected_language::DetectedLanguage;
        let line_ending = crate::workspace_server::host::docs::line_ending_named(&info.line_ending);
        let encoding = crate::workspace_server::host::docs::encoding_named(&info.encoding);
        let language = info
            .language
            .clone()
            .unwrap_or_else(|| DetectedLanguage::plain_text().name);
        let (registry, languages) = (self.grammar_registry.clone(), self.config.languages.clone());
        let config = self.config.clone();
        let Some(state) = self
            .windows
            .get_mut(&window)
            .and_then(|w| w.buffers.get_mut(&buffer))
        else {
            return;
        };
        if let Some(le) = line_ending.filter(|le| *le != state.buffer.line_ending()) {
            state.buffer.set_line_ending(le);
        }
        if let Some(enc) = encoding.filter(|enc| *enc != state.buffer.encoding()) {
            state.buffer.set_encoding(enc);
        }
        if state.language != language {
            let path = state.buffer.file_path().map(|p| p.to_path_buf());
            state.apply_language(DetectedLanguage::from_language_id(
                &language,
                path.as_deref(),
                &registry,
                &languages,
            ));
            state.apply_buffer_config(&config);
        }
    }

    /// What the active window's buffer `buffer` goes to window `target`
    /// with ([`Self::move_buffer_membership_to_window`]): a file's document,
    /// `target`'s from now on and this window's no more.
    ///
    /// A closing window's client lets go of every document it holds, so
    /// `target`'s own client opens the document, and only then does this
    /// window's let it go. An error leaves everything as it was: `target`
    /// is not on the document's workspace, and could not save it.
    pub(crate) fn backing_in_window(
        &mut self,
        buffer: BufferId,
        target: &fresh_core::WindowId,
    ) -> anyhow::Result<Backing> {
        let source = self.active_window.clone();
        let window = self.active_window();
        let path = window
            .file_buffers(true)
            .find_map(|(b, file)| (b == buffer).then(|| file.to_path_buf()));
        let (Some(path), Some((from, doc))) = (&path, window.shared_doc_of_buffer(buffer)) else {
            return Ok(match path {
                Some(_) => Backing::ReadOnlyFile,
                None => Backing::NoFile,
            });
        };
        let auto_revert = window.auto_reverts(buffer);
        let docs = self
            .windows
            .get(target)
            .and_then(|w| w.authority().shared_docs.clone())
            .filter(|docs| docs.workspace() == from.workspace())
            .ok_or_else(|| anyhow::anyhow!("the new workspace is not connected to its files"))?;
        // Its size was agreed to when the buffer was opened.
        let opened = docs.open(path, true)?;
        // The new client hears of every edit after the version it opened at,
        // so the buffer is brought there first.
        if let Err(e) = self.settle_shared_doc_at(source.clone(), buffer, opened.info.version) {
            docs.close(opened.info.doc, false);
            return Err(e);
        }
        let Some(old) = self
            .windows
            .get_mut(&source)
            .and_then(|w| w.buffers.take_doc(&buffer))
        else {
            docs.close(opened.info.doc, false);
            anyhow::bail!("the document is gone");
        };
        from.close(doc, false);
        let sync = DocSync {
            docs,
            doc: opened.info.doc,
            version: old.version,
            inflight: None,
            pending: Vec::new(),
            events: opened.events,
            stale_view: old.stale_view,
        };
        sync.set_auto_revert(auto_revert);
        Ok(Backing::Document(sync))
    }

    /// Every edit made here to buffer `buffer` of `window` acknowledged by
    /// the server: what a save writes.
    fn settle_shared_doc(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
    ) -> anyhow::Result<(Arc<SharedDocs>, u64)> {
        self.settle_shared_doc_at(window, buffer, 0)
    }

    /// [`Self::settle_shared_doc`], the buffer holding the server's edits up
    /// to `version` too.
    fn settle_shared_doc_at(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
        version: u64,
    ) -> anyhow::Result<(Arc<SharedDocs>, u64)> {
        let w = self
            .windows
            .get(&window)
            .ok_or_else(|| anyhow::anyhow!("Cannot save: the window is gone"))?;
        let (docs, doc) = w
            .shared_doc_of_buffer(buffer)
            .ok_or_else(|| anyhow::anyhow!("Cannot save: {}", w.why_no_document(buffer)))?;
        let deadline = std::time::Instant::now() + FLUSH_TIMEOUT;
        loop {
            self.sync_shared_doc(window.clone(), buffer);
            let settled = self
                .windows
                .get(&window)
                .and_then(|w| w.buffers.docs().get(&buffer))
                .is_none_or(|sync| sync.settled() && sync.version >= version);
            if settled {
                return Ok((docs, doc));
            }
            if std::time::Instant::now() > deadline {
                anyhow::bail!("Cannot save: the workspace server did not acknowledge the edits");
            }
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
    }

    /// Run `save`, the server's write of buffer `buffer` of `window` to
    /// `path`, as the buffer's own save is run: its hot-exit entry told
    /// first, and the buffer is the file's, saved, after.
    fn saved_by_server(
        &mut self,
        window: fresh_core::WindowId,
        buffer: BufferId,
        path: &Path,
        save: impl FnOnce() -> anyhow::Result<()>,
    ) -> anyhow::Result<()> {
        fn state(
            ed: &mut Editor,
            window: fresh_core::WindowId,
            buffer: BufferId,
        ) -> anyhow::Result<&mut EditorState> {
            ed.windows
                .get_mut(&window)
                .and_then(|w| w.buffers.get_mut(&buffer))
                .ok_or_else(|| anyhow::anyhow!("Cannot save: the buffer is gone"))
        }
        let s = state(self, window.clone(), buffer)?;
        let journaled = s.buffer.begin_external_save(path, s.buffer.written_len()?);
        if let Err(e) = save() {
            if let Ok(s) = state(self, window.clone(), buffer) {
                s.buffer.abandon_external_save(journaled);
            }
            // A save the server staged for sudo: its temp file is the
            // editor's now, read and deleted through the editor's own
            // filesystem (the workspace's host, here or over the server).
            if let Some(staged) = crate::workspace_server::protocol::client::sudo_staged(&e) {
                let fs = self
                    .windows
                    .get(&window)
                    .map(|w| Arc::clone(&w.authority().filesystem))
                    .ok_or_else(|| anyhow::anyhow!("Cannot save: the window is gone"))?;
                let staged = staged.clone();
                return Err(anyhow::anyhow!(
                    crate::model::buffer::SudoSaveRequired::adopt(
                        &fs,
                        staged.temp,
                        staged.dest.into_path_buf(),
                        staged.owner,
                        staged.mode,
                    )
                ));
            }
            return Err(e);
        }
        state(self, window, buffer)?
            .buffer
            .finalize_external_save(path.to_path_buf(), journaled)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::Config;
    use crate::config_io::DirectoryContext;

    /// An edit the server refuses leaves the buffer with text the document
    /// never had, waiting on an acknowledgement that never comes: it starts
    /// again from the server's text, says so, and its next edits reach the
    /// server.
    #[test]
    fn a_refused_edit_reloads_the_buffer_from_the_server() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        std::fs::create_dir(&project).unwrap();
        let file = project.join("a.txt");
        std::fs::write(&file, "hello\n").unwrap();
        let mut ed = Editor::for_test(
            Config::default(),
            80,
            24,
            Some(project.clone()),
            crate::workspace_server::editor_client::start_server(
                &DirectoryContext::for_testing(temp.path()).data_dir,
            ),
            DirectoryContext::for_testing(temp.path()),
            crate::view::color_support::ColorCapability::TrueColor,
            Arc::new(crate::model::filesystem::StdFileSystem),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap();
        let buffer = ed.open_file(&file).unwrap();
        ed.sync_shared_docs();
        let (docs, doc) = ed
            .active_window()
            .shared_doc_of_buffer(buffer)
            .expect("the file is the workspace's document");
        let text = |ed: &Editor| {
            ed.active_window()
                .buffers
                .get(&buffer)
                .unwrap()
                .buffer
                .to_string()
                .unwrap()
        };
        let on_server = |docs: &SharedDocs| match docs.current(doc).unwrap().1 {
            Current::Text(t) => t.text.as_bytes().to_vec(),
            _ => panic!("a small file's text"),
        };

        // The buffer goes its own way unsent, and an edit the document
        // cannot take goes to the server.
        {
            let s = ed.active_window_mut().buffers.get_mut(&buffer).unwrap();
            s.buffer.insert_bytes(0, b"XYZ".to_vec());
            s.buffer.take_journal();
        }
        let version = ed.active_window().buffers.docs()[&buffer].version;
        docs.edit(doc, version, vec![Prim::Del { pos: 100, len: 1 }]);
        ed.sync_shared_docs();
        assert_eq!(text(&ed), "hello\n");
        let said = ed
            .active_window()
            .status_message
            .clone()
            .unwrap_or_default();
        assert!(said.contains("the server refused an edit"), "{said}");

        ed.insert_text_in_buffer(buffer, 0, EditText::from_bytes(b"A".to_vec()), false);
        ed.sync_shared_docs();
        ed.sync_shared_docs();
        assert_eq!(on_server(&docs), b"Ahello\n");
        assert_eq!(text(&ed), "Ahello\n");
    }
}
