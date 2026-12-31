//! The documents' unsaved text, kept safe: the editor's hot exit and crash
//! recovery, done by the workspace server for every document it holds,
//! whichever client edits it (an editor window in this process, a browser,
//! an editor in another process).
//!
//! It is the editor's recovery, not a second one: the same store
//! ([`crate::services::recovery`], `<data dir>/recovery`), the same entries
//! and the same code that writes and reads them. A workspace holds its own
//! lease in the store, as a running editor does, so what it writes is its
//! live documents' while it runs, and anyone's to recover once it stops —
//! however it stops. The editor keeps writing entries only for its own
//! buffers that are no document of a server (an unnamed buffer before it is
//! first saved).
//!
//! - **Writing**: a document whose text changed since it was last written
//!   is written again, every interval, or when an editor in this process
//!   asks on its own clock ([`super::workspace::Workspace::write_recovery_now`]).
//!   A document with no unsaved text left (saved, reverted, undone back to
//!   its file) has its entry deleted.
//! - **Saving**: a document's save records itself in its entry before it
//!   writes the file (the buffer's own save does, through the entry it is
//!   backed by), and writes through a temporary file renamed over the old
//!   one (or, where that can't be done, in place with a copy kept): a crash
//!   on either side of the write is settled at the next start, and an
//!   interrupted write never leaves the file half-written without a copy.
//! - **Restoring**: a document a client opens for a file takes the unsaved
//!   text kept for that file that nobody holds, last edited under any root;
//!   so does one a client holds already when that text is let go later
//!   (another editor that had the file open exits: `doc.recover`), the text
//!   coming to every client holding it as an edit from the server.
//!   When a client asks what is left to show (`doc.unshown`), the rest of
//!   its workspace's unsaved text comes back, as documents no client holds
//!   yet, modified ([`Doc::unshown`]), with what was last edited on the root
//!   and is no saved workspace's: files', untitled documents' and an
//!   editor's unnamed buffers', which a client that has no store of its own
//!   (a browser) is shown as untitled documents. An untitled document comes
//!   back too when a client joins it by number; a new one takes a number
//!   that none kept has. A client can also pick any workspace's unnamed
//!   text to bring back here (`doc.unnamed`, `doc.recover_unnamed`).
//!   A file that changed on disk since comes back beside the file, as an
//!   untitled copy ([`Doc::copy_of`]), and so does the copy from then on,
//!   wherever the file is opened.
//! - **Stopping**: a workspace that stops writes what changed and lets its
//!   entries go as unsaved work anyone may restore; a dropped document's
//!   entry goes with it.
//! - **Untitled documents' view state**: kept with their entry, as the
//!   editor keeps an unnamed buffer's cursors and scroll for hot exit by its
//!   recovery id (`__unnamed__<id>`, in the editor's per-file store): written
//!   once the document has an entry, read when the entry brings it back,
//!   and deleted with the entry.

use crate::model::ot::Prim;
use crate::services::recovery::{
    self, Content, Home, RecoveryConfig, RecoveryEntry, RecoveryService, Taken, Taking, Unnamed,
};
use crate::workspace::PersistedFileWorkspace;
use crate::workspace_server::host::docs::{diff_bytes, Doc, Docs, Origin};
use crate::workspace_server::host::root::Fs;
use fresh_core::WindowId;
use fresh_editor_core::machine::Machine;
use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::time::Duration;

/// The prefix of an untitled document's name in its entry
/// (`RecoveryMetadata::buffer_name`), before its number.
const UNTITLED: &str = "Untitled-";

/// Whose unsaved text a client asks for.
pub struct Asking {
    workspace: WindowId,
    /// Every workspace's on the root, not its own only.
    everyones: bool,
    /// The saved workspaces, each shown its own.
    saved: HashSet<WindowId>,
}

impl Asking {
    /// Whether document `d`'s text is its to show.
    fn is_shown(&self, d: &Doc) -> bool {
        self.everyones || !recovery::is_anothers(d.owner.as_ref(), &self.workspace, &self.saved)
    }

    /// Show it `d`, a document holding unsaved text no client shows, if that
    /// is its to show. Every workspace's shown, each stays its own's
    /// ([`Doc::lent`]).
    pub fn show(&self, d: &mut Doc) -> bool {
        let shown = self.is_shown(d);
        d.lent = shown && self.everyones;
        shown
    }
}

/// How a restore edits a document a client holds: as an edit from the
/// server that every client holding it applies (the workspace sequences and
/// sends it, the document then unsaved), not under the clients' feet.
pub type EditHeld<'a> = &'a mut dyn FnMut(&mut Doc, Vec<Prim>) -> anyhow::Result<()>;

/// A workspace's hold on the recovery store.
pub struct Recovery {
    service: Mutex<RecoveryService>,
    /// The store's directory.
    base: PathBuf,
    /// The editor's data folder the store is in, whose per-file store keeps
    /// the untitled documents' view state.
    data_dir: PathBuf,
    /// The workspace, whose work a document's text is unless the window
    /// showing it is of another one on the root ([`Doc::owner`]).
    workspace: WindowId,
    /// The workspace's root: where its entries are recorded as last edited.
    root: PathBuf,
    /// The machine its files are on.
    machine: Machine,
    /// How often the documents are written, unless an editor paces it.
    pub interval: Duration,
}

impl Recovery {
    /// The recovery of the workspace `workspace` at `root` on `machine`, over
    /// the store in the editor's data folder `data_dir` (`recovery/`, the
    /// editor's); none when the configuration turns recovery off, or the
    /// store can't be written (said in the log).
    pub fn open(
        data_dir: &Path,
        config: &crate::config::Config,
        workspace: WindowId,
        root: &Path,
        machine: Machine,
    ) -> Option<Self> {
        if !config.editor.recovery_enabled {
            return None;
        }
        let base = data_dir.join("recovery");
        let service = RecoveryService::new(RecoveryConfig { enabled: true }, &base);
        if !service.is_enabled() {
            return None;
        }
        Some(Recovery {
            service: Mutex::new(service),
            base,
            data_dir: data_dir.to_path_buf(),
            workspace,
            root: root.to_path_buf(),
            machine,
            interval: Duration::from_secs(
                u64::from(config.editor.auto_recovery_save_interval_secs).max(1),
            ),
        })
    }

    /// The store's directory, which a save stages its in-place writes in
    /// (where the editor looks for interrupted ones).
    pub fn dir(&self) -> &Path {
        &self.base
    }

    /// Whether `d` holds text that is not in its file: a file's that
    /// differs from what it last read or saved (or whose file is gone), an
    /// untitled one's that is not empty.
    fn unsaved(d: &Doc) -> bool {
        if !d.buffer.is_modified() {
            return false;
        }
        match d.origin {
            Origin::Untitled(_) => !d.is_empty(),
            Origin::File(_) => {
                (d.disk.is_none() && !d.is_empty()) || !d.buffer.diff_since_saved().equal
            }
        }
    }

    /// Write the documents whose text changed since it was last written,
    /// and delete the entries of those with no unsaved text left.
    pub fn write(&self, docs: &mut Docs) {
        let mut service = self.service.lock().unwrap();
        for d in docs.docs.values_mut() {
            if !d.buffer.is_recovery_pending() {
                continue;
            }
            if !Self::unsaved(d) {
                d.buffer.set_recovery_pending(false);
                self.delete(&service, d);
                continue;
            }
            let id = d
                .recovery
                .get_or_insert_with(RecoveryService::new_entry_id)
                .clone();
            let name = d.origin.untitled().map(|n| format!("{UNTITLED}{n}"));
            let path = d.origin.path().map(Path::to_path_buf);
            let original = path.as_deref().map(|path| (path, d.on_disk()));
            let owner = d.owner.get_or_insert_with(|| self.workspace.clone());
            let home = self.home(owner);
            if let Err(e) = service.back_up(home, &id, &mut d.buffer, original, name.as_deref()) {
                tracing::warn!("Could not keep the unsaved text of {}: {e}", d.display());
                continue;
            }
            // An untitled document's view state, set before it had an
            // entry to be kept by.
            if let Err(e) = self.keep_view(d) {
                tracing::warn!("Could not keep the view state of {}: {e}", d.display());
            }
        }
    }

    /// The documents `client` holds are the work of its window's workspace
    /// `window` ([`Home::takes`]), but for another's that it was only shown
    /// ([`Doc::lent`]) and has not edited.
    pub fn take_for(&self, docs: &mut Docs, client: u64, window: &WindowId) {
        let home = Home {
            workspace: window,
            saved: crate::workspace::workspace_path_in(
                &self.data_dir.join("workspaces"),
                &self.root,
                window,
            )
            .exists(),
            root: &self.root,
            machine: &self.machine,
        };
        for d in docs.docs.values_mut() {
            let edited = d.buffer.is_recovery_pending();
            if !d.clients.contains(&client) || (d.lent && !edited) {
                continue;
            }
            d.lent = false;
            if !home.takes(d.owner.as_ref()) {
                continue;
            }
            d.owner = Some(window.clone());
            // An edited one's entry is about to be written, as its own
            if let (false, Some(entry)) = (edited, d.buffer.hot_exit_entry()) {
                home.take(entry);
            }
        }
    }

    /// The editor window that held documents `held` is closed: those left
    /// with unsaved text go back to the store, for whoever opens their file
    /// or their workspace next, on this server or another. Returns the
    /// documents that went.
    pub fn let_go(&self, docs: &mut Docs, held: &[u64]) -> Vec<Doc> {
        self.write(docs);
        let mut service = self.service.lock().unwrap();
        let mut gone = Vec::new();
        for id in held {
            let Some(d) = docs.docs.get(id) else {
                continue;
            };
            let (true, Some(entry)) = (d.clients.is_empty(), d.recovery.clone()) else {
                continue;
            };
            // Not written since its last edit, or still held: it stays here
            if d.buffer.is_recovery_pending() {
                continue;
            }
            if let Err(e) = service.release(&entry) {
                tracing::warn!(
                    "Could not let go of the unsaved text of {}: {e}",
                    d.display()
                );
                continue;
            }
            gone.extend(docs.close(0, *id, true));
        }
        gone
    }

    /// Keep untitled document `d`'s view state ([`Doc::view`]) by its
    /// entry, so it comes back with its text; nothing while it has no
    /// entry yet (its first write keeps it) or is a file's (kept per file).
    pub fn keep_view(&self, d: &Doc) -> std::io::Result<()> {
        match (&d.origin, &d.recovery, &d.view) {
            (Origin::Untitled(_), Some(id), Some(state)) => {
                PersistedFileWorkspace::save_unnamed_in(&self.data_dir, id, state.clone())
            }
            _ => Ok(()),
        }
    }

    /// `d` has no unsaved text to keep any more (saved, reloaded, given
    /// up): its entry is deleted.
    pub fn forget(&self, d: &mut Doc) {
        self.delete(&self.service.lock().unwrap(), d);
    }

    /// Delete `d`'s entry, and the view state kept by it.
    fn delete(&self, service: &RecoveryService, d: &mut Doc) {
        let Some(id) = d.recovery.take() else {
            return;
        };
        d.buffer.clear_hot_exit_entry();
        if let Some(dir) = service.entry_dir(&id) {
            if let Err(e) = RecoveryService::delete_entry_dir(&dir) {
                tracing::warn!("Could not delete recovery entry {id}: {e}");
            }
        }
        if let Err(e) = PersistedFileWorkspace::remove_unnamed_in(&self.data_dir, &id) {
            tracing::warn!("Could not delete the view state kept by recovery entry {id}: {e}");
        }
    }

    /// The documents' unsaved text is given up (their workspace is closed
    /// without keeping it): their entries are deleted, and nothing more is
    /// written for them.
    pub fn discard(&self, docs: &mut Docs) {
        let service = self.service.lock().unwrap();
        for d in docs.docs.values_mut() {
            d.buffer.set_recovery_pending(false);
            self.delete(&service, d);
        }
    }

    /// The workspace stops: what changed is written, and the entries of the
    /// documents still holding unsaved text are let go, as unsaved work for
    /// whoever opens the workspace next; the rest are deleted.
    pub fn end(&self, docs: &mut Docs) {
        self.write(docs);
        let keep: HashSet<String> = docs
            .docs
            .values()
            .filter_map(|d| d.recovery.clone())
            .collect();
        self.service.lock().unwrap().end_session(&keep);
    }

    /// Bring back the unsaved text nobody holds that is `asking`'s to show,
    /// as documents no client holds yet: files' (of any version's store),
    /// untitled documents', and an editor's unnamed buffers' (an editor
    /// restores those itself before it asks). Asked for by a client about to
    /// show what came back. Returns the documents that came back.
    pub fn restore(
        &self,
        docs: &mut Docs,
        fs: &Fs,
        asking: &Asking,
        held: EditHeld<'_>,
    ) -> Vec<u64> {
        let restored: Vec<u64> = self
            .list(asking)
            .iter()
            .filter_map(|e| self.restore_entry(docs, fs, e, held))
            .collect();
        if !restored.is_empty() {
            tracing::info!(
                "Restored {} unsaved document(s) of {}",
                restored.len(),
                self.root.display()
            );
        }
        restored
    }

    /// Bring back the workspace's untitled documents numbered `n` that nobody
    /// holds, for a client to join by that number (a browser reopening its
    /// tabs).
    pub fn restore_untitled(&self, docs: &mut Docs, fs: &Fs, n: u64) {
        for entry in self.list(&self.asking(None, false)) {
            if untitled_number(&entry) == Some(n) {
                // It comes back as a new one, which no client holds.
                self.restore_entry(docs, fs, &entry, &mut |_, _| Ok(()));
            }
        }
    }

    /// The numbers of the untitled documents kept in the store that would
    /// come back to this workspace: a new one takes none of them.
    pub fn untitled_numbers(&self) -> HashSet<u64> {
        let entries = self.list(&self.asking(None, false));
        entries.iter().filter_map(untitled_number).collect()
    }

    /// The unsaved text of unnamed buffers and untitled documents that no
    /// running editor holds, any workspace's, for the user to pick from.
    pub fn list_unnamed(&self) -> Vec<Unnamed> {
        self.service.lock().unwrap().list_unnamed()
    }

    /// Bring back entry `id`, picked from [`Self::list_unnamed`], as an
    /// untitled document no client holds yet: this workspace's work from now
    /// on, whosever it was. Returns the document.
    pub fn restore_unnamed(&self, docs: &mut Docs, fs: &Fs, id: &str) -> Option<u64> {
        let kept = self.list_unnamed().into_iter().find(|u| u.entry.id == id)?;
        let doc = self.restore_entry(docs, fs, &kept.entry, &mut |_, _| Ok(()))?;
        let d = docs.docs.get_mut(&doc)?;
        if let Some(entry) = d.buffer.hot_exit_entry() {
            self.home(&self.workspace).take(entry);
        }
        d.owner = Some(self.workspace.clone());
        Some(doc)
    }

    /// The text to show in workspace `workspace` (none: the server's own).
    pub fn asking(&self, workspace: Option<WindowId>, everyones: bool) -> Asking {
        Asking {
            workspace: workspace.unwrap_or_else(|| self.workspace.clone()),
            everyones,
            saved: crate::workspace::workspace_ids_in(&self.data_dir.join("workspaces")),
        }
    }

    /// The unsaved text nobody holds that is `asking`'s to show.
    fn list(&self, asking: &Asking) -> Vec<RecoveryEntry> {
        self.service.lock().unwrap().list_for_workspace(
            &asking.workspace,
            &self.root,
            &self.machine,
            [asking.workspace.clone()],
            &asking.saved,
            asking.everyones,
        )
    }

    /// Saved workspace `workspace` on this server's root.
    fn home<'a>(&'a self, workspace: &'a WindowId) -> Home<'a> {
        Home {
            workspace,
            saved: true,
            root: &self.root,
            machine: &self.machine,
        }
    }

    /// The unsaved text kept for document `id`'s file that nobody holds,
    /// last edited under any root, comes back into it (just opened for its
    /// file, or held by a client when that text was let go: `held` edits
    /// it then), or beside it when it holds unsaved text of its own or the
    /// file changed on disk since; and so do the copies that came back
    /// beside it before. Returns the documents it went to.
    pub fn restore_file(&self, docs: &mut Docs, fs: &Fs, id: u64, held: EditHeld<'_>) -> Vec<u64> {
        let Some(path) = docs
            .docs
            .get(&id)
            .and_then(|d| d.origin.path())
            .map(Path::to_path_buf)
        else {
            return Vec::new();
        };
        let entries = self
            .service
            .lock()
            .unwrap()
            .list_recoverable(None, Some(&self.machine));
        entries
            .iter()
            .filter(|e| {
                [&e.metadata.original_path, &e.metadata.copy_of]
                    .into_iter()
                    .any(|p| p.as_deref() == Some(path.as_path()))
            })
            .filter_map(|e| self.restore_entry(docs, fs, e, held))
            .collect()
    }

    /// Take `entry` over and put its text in a document: its file's, or,
    /// when that file changed on disk since or its document already holds
    /// unsaved text of its own, an untitled copy beside it; an untitled
    /// document for an untitled one. A document a client holds is edited by
    /// `held`. Returns the document; what it could not restore stays in the
    /// store, said in the log.
    fn restore_entry(
        &self,
        docs: &mut Docs,
        fs: &Fs,
        entry: &RecoveryEntry,
        held: EditHeld<'_>,
    ) -> Option<u64> {
        // Its file as its document holds it, which its text goes over.
        let file = match entry.metadata.original_path.as_deref() {
            Some(path) => match docs.load(path, fs.clone()) {
                Ok(file) => Some(file),
                Err(e) => {
                    tracing::warn!("Unsaved work {} waits: {}: {e:#}", entry.id, path.display());
                    return None;
                }
            },
            None => None,
        };
        let to = self.restore_beside(docs, fs, entry, file.map(|(id, _)| id), held);
        if let Some((id, true)) = file {
            if to != Some(id) {
                // Opened only for this, and not what it went to
                docs.release(id);
            }
        }
        to
    }

    /// [`Self::restore_entry`], `file` its file's document.
    fn restore_beside(
        &self,
        docs: &mut Docs,
        fs: &Fs,
        entry: &RecoveryEntry,
        file: Option<u64>,
        held: EditHeld<'_>,
    ) -> Option<u64> {
        // The numbers a copy must not take
        let kept = self.untitled_numbers();
        let mut service = self.service.lock().unwrap();
        let file = file.and_then(|id| docs.docs.get(&id));
        let on_disk = file.map(Doc::on_disk);
        // Its file's document can hold unsaved text of its own (another
        // version of the file): this one comes back beside it.
        let into = file.filter(|d| !d.buffer.is_modified()).map(|d| d.id);
        let Taking::Taken(taken) = service.take(entry, on_disk.as_ref()) else {
            return None;
        };
        let Taken {
            entry,
            content,
            mut copy_of,
            incomplete: _,
        } = *taken;
        let give_back = |service: &mut RecoveryService, why: &str| {
            service.give_back_taken(&entry.id, why);
            None
        };
        let id = match (&copy_of, entry.metadata.original_path.clone(), into) {
            (None, Some(_), Some(id)) => id,
            (None, Some(path), None) => {
                if matches!(content, Content::Chunks(_)) {
                    return give_back(
                        &mut service,
                        "its file's document holds other unsaved changes",
                    );
                }
                copy_of = Some(path);
                docs.create_untitled(None, &kept, fs.clone())
            }
            (Some(_), ..) => docs.create_untitled(None, &kept, fs.clone()),
            (None, None, _) => docs.create_untitled(untitled_number(&entry), &kept, fs.clone()),
        };
        let Some(d) = docs.docs.get_mut(&id) else {
            return give_back(&mut service, "its document went");
        };
        if d.clients.is_empty() {
            recovery::fill(&mut d.buffer, content);
        } else {
            // A client holds it, clean: the text comes as an edit from the
            // server, which every client holding it applies.
            let prims = match content {
                Content::Whole(bytes) => match d.full_bytes() {
                    Ok(old) => diff_bytes(&old, &bytes),
                    Err(e) => {
                        return give_back(&mut service, &format!("cannot read its document: {e}"))
                    }
                },
                Content::Chunks(chunks) => chunks
                    .into_iter()
                    .rev()
                    .flat_map(|c| {
                        let del = (c.original_len > 0).then_some(Prim::Del {
                            pos: c.offset,
                            len: c.original_len,
                        });
                        let ins = (!c.content.is_empty()).then(|| Prim::Ins {
                            pos: c.offset,
                            text: c.content.into(),
                        });
                        del.into_iter().chain(ins)
                    })
                    .collect(),
            };
            if let Err(e) = held(d, prims) {
                return give_back(&mut service, &format!("its document took no edit: {e:#}"));
            }
        }
        d.buffer.set_backed_by(entry.handle());
        d.recovery = Some(entry.id.clone());
        d.owner = entry.metadata.workspace_id.clone();
        d.unshown = d.clients.is_empty();
        if d.origin.untitled().is_some() && entry.metadata.original_path.is_none() {
            // An untitled document's view state comes back with it.
            d.view = PersistedFileWorkspace::load_unnamed_in(&self.data_dir, &entry.id);
        }
        d.copy_of = copy_of.or_else(|| entry.metadata.copy_of.clone());
        if let Some(n) = d.origin.untitled() {
            // Kept as the untitled document it now is: a client can join it
            // by its number, and a copy never comes back over the file it
            // was copied from.
            let name = format!("{UNTITLED}{n}");
            if let Err(e) = entry.handle().set_untitled(&name, d.copy_of.as_deref()) {
                tracing::warn!("{name}: not recorded as its number: {e}");
            }
        }
        Some(id)
    }
}

/// The number of the untitled document `entry` was written for; none for
/// another kind of entry (a file's, an editor's unnamed buffer's).
pub(crate) fn untitled_number(entry: &RecoveryEntry) -> Option<u64> {
    if entry.metadata.original_path.is_some() {
        return None;
    }
    entry
        .metadata
        .buffer_name
        .as_deref()?
        .strip_prefix(UNTITLED)?
        .parse()
        .ok()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::Canonical;
    use crate::model::ot::Prim;
    use crate::workspace_server::host::authority::HostSpec;
    use crate::workspace_server::host::orchestrator::tests::C;
    use crate::workspace_server::host::orchestrator::{self, Open, Orchestrator};
    use crate::workspace_server::host::registry::Registry;
    use fresh_editor_core::model::filesystem::{
        default_search_file, DirEntry, FileMetadata, FilePermissions, FileReader,
        FileSearchOptions, FileSystem, FileWriter, ReplaceError, SearchMatch, StdFileSystem,
        WalkEntry, WalkOptions,
    };
    use fresh_editor_core::model::host_path::{AsHostPath, HostPath, HostPathBuf, PathStyle};
    use serde_json::{json, Value};
    use std::io::{self, Write};
    use std::sync::Arc;

    const ORIGINAL: &str = "original\n";

    fn local() -> Fs {
        Arc::new(StdFileSystem)
    }

    /// A workspace server keeping its state in `data`, as a running one
    /// does (with a registry: its workspaces keep recovery).
    fn server(data: &Path) -> Orchestrator {
        Orchestrator::new(Some(Registry::at(
            Arc::new(StdFileSystem),
            data.to_path_buf(),
        )))
    }

    /// A client of `orch` working in the workspace at `root`.
    fn client(orch: &Orchestrator, root: &Path) -> C {
        let ws = orch
            .open(&Open::new(HostSpec::Local, root.to_str().unwrap(), true))
            .unwrap()
            .0;
        orchestrator::tests::client(orch, &ws.id).0
    }

    /// The recovery of workspace `ws` at `root`, over the store in `data`.
    fn recovery_of(data: &Path, root: &Path) -> Recovery {
        Recovery::open(
            data,
            &crate::config::Config::default(),
            WindowId::from_string("ws"),
            root,
            Machine::ThisComputer,
        )
        .unwrap()
    }

    fn call(orch: &Orchestrator, c: &C, op: &str, m: Value) -> Value {
        orch.ask(c, op, &m).unwrap()
    }

    fn text(orch: &Orchestrator, c: &C, info: &Value) -> String {
        let end = info["len"].as_u64().unwrap();
        let text: crate::model::ot::Text = serde_json::from_value(
            call(
                orch,
                c,
                "doc.text",
                json!({"doc": info["doc"], "start": 0, "end": end}),
            )["text"]
                .clone(),
        )
        .unwrap();
        String::from_utf8(text.into_bytes()).unwrap()
    }

    fn insert(doc: &mut Doc, at: usize, s: &str) {
        let base = doc.version;
        doc.edit(
            base,
            vec![Prim::Ins {
                pos: at,
                text: s.into(),
            }],
            false,
        )
        .unwrap();
    }

    /// The ids of the entries in the store at `base`, held or not.
    fn entries(base: &Path) -> Vec<String> {
        crate::services::recovery::all_entries(base)
            .into_iter()
            .map(|e| e.id)
            .collect()
    }

    /// Closing a workspace that holds unsaved text (no `discard`) leaves it
    /// in the recovery store, as the editor's `close_window` does: opened
    /// again, the workspace has it back; the file itself is never written.
    #[test]
    fn a_workspace_closed_with_unsaved_text_keeps_it_for_the_next_open() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        let orch = server(data.path());
        let c = client(&orch, root.path());
        let doc = call(&orch, &c, "doc.open", json!({"path": "a.txt"}))["doc"].clone();
        call(
            &orch,
            &c,
            "doc.edit",
            json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["UNSAVED "]}]}),
        );
        call(&orch, &c, "workspace.close", json!({"workspace": c.ws}));
        assert!(orch.workspace(&c.ws).is_none(), "closed");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);

        let c = client(&orch, root.path());
        let info = call(&orch, &c, "doc.open", json!({"path": "a.txt"}));
        assert_eq!(info["modified"], json!(true));
        assert_eq!(text(&orch, &c, &info), "UNSAVED original\n");
    }

    /// A file's unsaved text and an untitled document's, edited through a
    /// server that then stops, come back as unsaved when a new server opens
    /// the workspace again; the file itself is never written. Saving the
    /// file then leaves nothing to recover.
    #[test]
    fn unsaved_text_comes_back_when_the_workspace_opens_again() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        let untitled = {
            let orch = server(data.path());
            let c = client(&orch, root.path());
            let doc = call(&orch, &c, "doc.open", json!({"path": "a.txt"}))["doc"].clone();
            call(
                &orch,
                &c,
                "doc.edit",
                json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["UNSAVED "]}]}),
            );
            let new = call(&orch, &c, "doc.new", json!({}));
            call(
                &orch,
                &c,
                "doc.edit",
                json!({"doc": new["doc"], "base": new["version"], "ops": [{"t": "ins", "pos": 0, "text": ["scratch"]}]}),
            );
            orch.shutdown();
            new["untitled"].as_u64().unwrap()
        };
        assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);

        let orch = server(data.path());
        let c = client(&orch, root.path());
        let unshown = call(&orch, &c, "doc.unshown", json!({}))["docs"]
            .as_array()
            .unwrap()
            .len();
        assert_eq!(
            unshown, 2,
            "both documents are back, shown by no client yet"
        );
        let info = call(&orch, &c, "doc.open", json!({"path": "a.txt"}));
        assert_eq!(info["modified"], json!(true));
        assert_eq!(text(&orch, &c, &info), "UNSAVED original\n");
        let scratch = call(&orch, &c, "doc.open", json!({"untitled": untitled}));
        assert_eq!(scratch["modified"], json!(true));
        assert_eq!(text(&orch, &c, &scratch), "scratch");

        call(&orch, &c, "doc.save", json!({"doc": info["doc"]}));
        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            "UNSAVED original\n"
        );
        call(
            &orch,
            &c,
            "doc.close",
            json!({"doc": scratch["doc"], "discard": true}),
        );
        assert_eq!(
            entries(&data.path().join("recovery")),
            Vec::<String>::new(),
            "saved and discarded: nothing is left to recover"
        );
        orch.shutdown();
    }

    /// Two windows, each a saved workspace on the folder, share a server.
    /// The text edited in one goes back to the store as its work when it
    /// closes. The other is not shown it; asking for every workspace's, it
    /// is, and the work stays the first's until it is edited there.
    #[test]
    fn a_windows_unsaved_text_is_its_own_until_another_edits_it() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        let orch = server(data.path());
        // Keeps the workspace running, as a browser on it does
        let browser = client(&orch, root.path());
        for id in ["one", "two"] {
            let path = crate::workspace::workspace_path_in(
                &data.path().join("workspaces"),
                root.path(),
                &WindowId::from_string(id),
            );
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, "{}").unwrap();
        }
        let edit = |c: &C, info: &Value| {
            let ops = json!([{"t": "ins", "pos": 0, "text": ["UNSAVED "]}]);
            call(
                &orch,
                c,
                "doc.edit",
                json!({"doc": info["doc"], "base": info["version"], "ops": ops}),
            );
        };
        // The store's only entry: whose it is, and whether it is held
        let kept = || {
            let entries = crate::services::recovery::all_entries(&data.path().join("recovery"));
            assert_eq!(entries.len(), 1);
            let owner = entries[0].metadata.workspace_id.clone().unwrap();
            let mut folders = entries[0].metadata_path.components();
            let held = folders.any(|c| c.as_os_str() == "held");
            (owner.to_string(), held)
        };
        let unshown = |c: &C, m: Value| {
            let docs = call(&orch, c, "doc.unshown", m)["docs"].clone();
            docs.as_array().unwrap().len()
        };

        let (one, _rx) = orchestrator::tests::client(&orch, &browser.ws);
        let info = call(&orch, &one, "doc.open", json!({"path": "a.txt"}));
        edit(&one, &info);
        call(&orch, &one, "recovery.write", json!({"window": "one"}));
        assert_eq!(kept(), ("one".into(), true));
        orch.drop_client(one.id);
        assert_eq!(kept(), ("one".into(), false), "let go, still its work");

        let (two, _rx) = orchestrator::tests::client(&orch, &browser.ws);
        assert_eq!(unshown(&two, json!({"window": "two"})), 0);
        assert_eq!(
            unshown(&two, json!({"window": "two", "everyones": true})),
            1
        );
        let info = call(&orch, &two, "doc.open", json!({"path": "a.txt"}));
        assert_eq!(text(&orch, &two, &info), "UNSAVED original\n");
        call(&orch, &two, "recovery.write", json!({"window": "two"}));
        assert_eq!(kept().0, "one", "only shown");
        edit(&two, &info);
        call(&orch, &two, "recovery.write", json!({"window": "two"}));
        assert_eq!(kept().0, "two", "edited");
        orch.shutdown();
    }

    /// A window that is no saved workspace (`fresh FILE`) shows the unsaved
    /// text of a file it opens, which stays the work of the workspace it is
    /// of; opened by a saved one, it is that one's from then on, its entry's
    /// text left as it was.
    #[test]
    fn only_a_saved_workspace_takes_anothers_file() {
        let base = tempfile::tempdir().unwrap();
        let root = base.path().canonical().unwrap();
        let mut service = RecoveryService::new(RecoveryConfig { enabled: true }, base.path());
        let home = |workspace, saved| Home {
            workspace,
            saved,
            root: &root,
            machine: &Machine::ThisComputer,
        };
        let (one, two) = (WindowId::from_string("one"), WindowId::from_string("two"));
        let mut buffer = crate::model::buffer::TextBuffer::from_str_test("text");
        service
            .back_up(home(&one, false), "e", &mut buffer, None, None)
            .unwrap();
        let entry = || crate::services::recovery::all_entries(base.path()).remove(0);
        let owner = || entry().metadata.workspace_id.unwrap();
        assert_eq!(owner(), one, "no one's before: recorded, saved or not");
        service
            .back_up(home(&two, false), "e", &mut buffer, None, None)
            .unwrap();
        assert_eq!(owner(), one, "left to it");
        assert!(!home(&two, false).takes(Some(&one)));
        assert!(home(&two, true).takes(Some(&one)));
        home(&two, true).take(buffer.hot_exit_entry().unwrap());
        assert_eq!(owner(), two);
        assert!(matches!(
            service.load_recovery(&entry(), None).unwrap(),
            recovery::RecoveryResult::Recovered { content, .. } if content == b"text"
        ));
    }

    /// An editor's unnamed buffer, which has no number, comes back as an
    /// untitled document for a client with no store of its own (a browser):
    /// that of a workspace on this root when it asks what is unshown, any
    /// other's when the user picks it, and it is this one's from then on.
    /// None of their numbers is one a kept document has.
    #[test]
    fn an_editors_unnamed_buffers_come_back_as_documents() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let base = data.path().join("recovery");
        let here = root.path().canonical().unwrap();
        let far = data.path().canonical().unwrap();
        {
            let mut editor = RecoveryService::new(RecoveryConfig { enabled: true }, &base);
            let of = WindowId::from_string("another");
            for (root, id, name) in [
                (&here, "note", None),
                (&here, "numbered", Some("Untitled-1")),
                (&far, "elsewhere", None),
            ] {
                let home = Home {
                    workspace: &of,
                    saved: true,
                    root,
                    machine: &Machine::ThisComputer,
                };
                let mut buffer = crate::model::buffer::TextBuffer::from_str_test(id);
                editor.back_up(home, id, &mut buffer, None, name).unwrap();
            }
        }
        let recovery = recovery_of(data.path(), root.path());
        assert_eq!(recovery.untitled_numbers(), HashSet::from([1]));
        let mut docs = Docs::default();
        let asking = recovery.asking(None, false);
        recovery.restore(&mut docs, &local(), &asking, &mut |_, _| Ok(()));
        let shown = |docs: &mut Docs| {
            let mut shown: Vec<_> = docs
                .docs
                .values_mut()
                .map(|d| {
                    let n = d.origin.untitled().unwrap();
                    (d.full_text().unwrap(), n)
                })
                .collect();
            shown.sort();
            shown
        };
        let both = shown(&mut docs);
        assert_eq!(both.len(), 2);
        assert_eq!(both[1], ("numbered".to_string(), 1));
        // Each is kept as the document it now is
        let mut names: Vec<_> = crate::services::recovery::entries_for_root(&base, &here)
            .into_iter()
            .map(|e| e.metadata.buffer_name.unwrap())
            .collect();
        names.sort();
        assert_eq!(names, ["Untitled-1", "Untitled-2"]);

        let kept = recovery.list_unnamed();
        assert_eq!(kept.len(), 1);
        assert_eq!(kept[0].text.as_deref(), Some("elsewhere"));
        let id = recovery.restore_unnamed(&mut docs, &local(), "elsewhere");
        let d = docs.get(id.unwrap()).unwrap();
        assert_eq!(d.owner, Some(recovery.workspace.clone()));
        assert_eq!(shown(&mut docs)[0].0, "elsewhere");
        assert!(recovery.list_unnamed().is_empty());
        let owned = crate::services::recovery::entries_for_root(&base, &here);
        assert_eq!(owned.len(), 3);
    }

    /// An untitled document's view state, set before its text had a
    /// recovery entry, is kept by that entry and comes back with the text
    /// when a new server opens the workspace again, as the editor's hot exit
    /// brings an unnamed buffer's cursor and scroll back; it goes with the
    /// entry.
    #[test]
    fn an_untitled_documents_view_state_comes_back_with_its_text() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let serve = || {
            server(data.path()).with_directories(crate::config_io::DirectoryContext::for_testing(
                &data.path().join("editor"),
            ))
        };
        let untitled = {
            let orch = serve();
            let c = client(&orch, root.path());
            let new = call(&orch, &c, "doc.new", json!({}));
            call(
                &orch,
                &c,
                "doc.edit",
                json!({"doc": new["doc"], "base": new["version"], "ops": [{"t": "ins", "pos": 0, "text": ["one\ntwo\n"]}]}),
            );
            call(
                &orch,
                &c,
                "view_state.set",
                json!({"doc": new["doc"], "state": {"cursor": {"position": 6, "anchor": 4}, "scroll": {"top_byte": 4, "left_column": 1}}}),
            );
            orch.shutdown();
            new["untitled"].as_u64().unwrap()
        };
        let kept = || -> Vec<String> {
            std::fs::read_dir(data.path().join("file_states"))
                .map(|d| {
                    d.filter_map(|e| e.ok())
                        .map(|e| e.file_name().to_string_lossy().into_owned())
                        .collect()
                })
                .unwrap_or_default()
        };
        assert_eq!(kept().len(), 1, "kept by its entry: {:?}", kept());

        let orch = serve();
        let c = client(&orch, root.path());
        let scratch = call(&orch, &c, "doc.open", json!({"untitled": untitled}));
        let got =
            call(&orch, &c, "view_state.get", json!({"doc": scratch["doc"]}))["state"].clone();
        assert_eq!(got["cursor"]["position"], 6);
        assert_eq!(got["cursor"]["anchor"], 4);
        assert_eq!(got["scroll"]["top_byte"], 4);
        assert_eq!(got["scroll"]["left_column"], 1);

        // Given up: its view state goes with its entry.
        call(
            &orch,
            &c,
            "doc.close",
            json!({"doc": scratch["doc"], "discard": true}),
        );
        assert_eq!(kept(), Vec::<String>::new());
        orch.shutdown();
    }

    /// A file that changed on disk after its unsaved text was kept comes
    /// back as an untitled copy, and says so wherever a client meets it
    /// (`doc.unshown`, its info), until it is saved as a file of its own.
    #[test]
    fn a_copy_of_a_file_changed_on_disk_says_whose_copy_it_is() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        {
            let orch = server(data.path());
            let c = client(&orch, root.path());
            let doc = call(&orch, &c, "doc.open", json!({"path": "a.txt"}))["doc"].clone();
            call(
                &orch,
                &c,
                "doc.edit",
                json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["UNSAVED "]}]}),
            );
            orch.shutdown();
        }
        std::fs::write(&file, "changed meanwhile\n").unwrap();
        // Changed a while after: the store tells a change by the file's
        // modification time, in whole seconds.
        std::fs::File::options()
            .write(true)
            .open(&file)
            .unwrap()
            .set_modified(std::time::SystemTime::now() + std::time::Duration::from_secs(5))
            .unwrap();

        let orch = server(data.path());
        let c = client(&orch, root.path());
        let unshown = call(&orch, &c, "doc.unshown", json!({}))["docs"].clone();
        let file_name = file.canonical().unwrap().to_string_lossy().into_owned();
        assert_eq!(unshown.as_array().unwrap().len(), 1);
        assert_eq!(unshown[0]["path"], Value::Null);
        assert_eq!(unshown[0]["copy_of"], json!(file_name));
        let n = unshown[0]["untitled"].clone();
        let copy = call(&orch, &c, "doc.open", json!({"untitled": n}));
        assert_eq!(copy["copy_of"], json!(file_name));
        assert_eq!(copy["modified"], json!(true));
        assert_eq!(text(&orch, &c, &copy), "UNSAVED original\n");
        orch.shutdown();

        // It stays the file's copy: opening the file, asked for alone,
        // brings it back beside it.
        let orch = server(data.path());
        let c = client(&orch, root.path());
        let info = call(&orch, &c, "doc.open", json!({"path": "a.txt"}));
        assert_eq!(text(&orch, &c, &info), "changed meanwhile\n");
        let beside = call(&orch, &c, "doc.recover", json!({"docs": [info["doc"]]}))["docs"].clone();
        assert_eq!(beside.as_array().unwrap().len(), 1);
        assert_eq!(beside[0]["copy_of"], json!(file_name));
        let copy = call(
            &orch,
            &c,
            "doc.open",
            json!({"untitled": beside[0]["untitled"]}),
        );
        assert_eq!(text(&orch, &c, &copy), "UNSAVED original\n");

        let saved = call(
            &orch,
            &c,
            "doc.save_as",
            json!({"doc": copy["doc"], "path": root.path().join("b.txt").to_string_lossy()}),
        );
        assert_eq!(saved["copy_of"], Value::Null, "saved: a file of its own");
        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            "changed meanwhile\n"
        );
        orch.shutdown();
    }

    /// Unsaved text let go after its file's document was opened (another
    /// editor had the file open, and is gone) comes into that document when
    /// a client asks (`doc.recover`), as an edit from the server; into an
    /// untitled copy beside it once the document holds unsaved text of its
    /// own.
    #[test]
    fn unsaved_text_let_go_later_comes_into_the_open_document() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        let orch = server(data.path());
        let c = client(&orch, root.path());
        let doc = call(&orch, &c, "doc.open", json!({"path": "a.txt"}))["doc"].clone();
        // Another editor's unsaved text of the file, left when it dies.
        let left = |text: &str| {
            let recovery = recovery_of(data.path(), root.path());
            let mut docs = Docs::default();
            let (id, _) = docs.open(1, &file, local()).unwrap();
            insert(docs.get(id).unwrap(), 0, text);
            recovery.write(&mut docs);
        };
        let info = |orch: &Orchestrator| call(orch, &c, "doc.info", json!({ "doc": doc }));

        left("UNSAVED ");
        let r = call(&orch, &c, "doc.recover", json!({ "docs": [doc] }));
        assert_eq!(r["docs"][0]["doc"], doc);
        assert_eq!(info(&orch)["modified"], json!(true));
        assert_eq!(text(&orch, &c, &info(&orch)), "UNSAVED original\n");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);

        left("OTHER ");
        let r = call(&orch, &c, "doc.recover", json!({ "docs": [doc] }));
        let copy = &r["docs"][0];
        assert!(copy["untitled"].is_u64(), "{r}");
        assert!(copy["copy_of"].as_str().unwrap().ends_with("a.txt"), "{r}");
        assert_eq!(text(&orch, &c, &info(&orch)), "UNSAVED original\n");
        let shown = call(
            &orch,
            &c,
            "doc.open",
            json!({ "untitled": copy["untitled"] }),
        );
        assert_eq!(text(&orch, &c, &shown), "OTHER original\n");

        // Nothing left: nothing comes.
        let r = call(&orch, &c, "doc.recover", json!({ "docs": [doc] }));
        assert_eq!(r["docs"], json!([]));
        orch.shutdown();
    }

    /// A server that dies without stopping (its lease let go, its entries
    /// still held under it) leaves what it last wrote for the next one.
    #[test]
    fn a_crashed_servers_unsaved_text_comes_back() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let base = data.path().join("recovery");
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        {
            let recovery = recovery_of(data.path(), root.path());
            let mut docs = Docs::default();
            let (id, _) = docs.open(1, &file, local()).unwrap();
            insert(docs.get(id).unwrap(), 0, "UNSAVED ");
            recovery.write(&mut docs);
            // Dropped without `end`: a crash.
        }

        let recovery = recovery_of(data.path(), root.path());
        let mut docs = Docs::default();
        assert_eq!(
            recovery
                .restore(
                    &mut docs,
                    &local(),
                    &recovery.asking(None, false),
                    &mut |_, _| Ok(()),
                )
                .len(),
            1
        );
        let d = docs.docs.values_mut().next().unwrap();
        assert!(d.unshown && d.buffer.is_modified());
        assert_eq!(d.bytes(0, d.len()).unwrap(), b"UNSAVED original\n");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);

        // Undone back to its file: no unsaved text, no entry.
        let len = "UNSAVED ".len();
        let base_version = d.version;
        d.edit(base_version, vec![Prim::Del { pos: 0, len }], false)
            .unwrap();
        recovery.write(&mut docs);
        assert_eq!(entries(&base), Vec::<String>::new());
    }

    /// A save interrupted part-way (the disk filling up, or the process
    /// dying, before the new file replaces the old) leaves the file as it
    /// was, and the unsaved text still kept: the server that comes next
    /// brings it back.
    #[test]
    fn an_interrupted_save_leaves_the_file_as_it_was() {
        let (data, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let file = root.path().join("a.txt");
        std::fs::write(&file, ORIGINAL).unwrap();
        let interrupted: Fs = Arc::new(Interrupted(StdFileSystem));
        {
            let recovery = recovery_of(data.path(), root.path());
            let mut docs = Docs::default();
            let (id, _) = docs.open(1, &file, interrupted.clone()).unwrap();
            let d = docs.get(id).unwrap();
            insert(d, ORIGINAL.len(), "NEW LINE\n");
            recovery.write(&mut docs);
            let d = docs.get(id).unwrap();
            assert!(d.save(recovery.dir(), false).is_err());
            assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);
            assert!(
                d.buffer.is_modified(),
                "what was not saved is still unsaved"
            );
            // And the server dies before anything else happens.
        }

        let recovery = recovery_of(data.path(), root.path());
        let mut docs = Docs::default();
        assert_eq!(
            recovery
                .restore(
                    &mut docs,
                    &local(),
                    &recovery.asking(None, false),
                    &mut |_, _| Ok(()),
                )
                .len(),
            1
        );
        let d = docs.docs.values_mut().next().unwrap();
        assert_eq!(d.bytes(0, d.len()).unwrap(), b"original\nNEW LINE\n");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), ORIGINAL);
    }

    /// The local filesystem, on which replacing a file stops after writing
    /// half of the new one beside it, before it is renamed over the old.
    struct Interrupted(StdFileSystem);

    impl FileSystem for Interrupted {
        fn style(&self) -> PathStyle {
            self.0.style()
        }
        fn replace_file_preserving_identity(
            &self,
            path: &HostPath,
            data: &[u8],
        ) -> Result<(), ReplaceError> {
            let mut temp = path.as_path().as_os_str().to_owned();
            temp.push(".partial");
            let mut out = self
                .0
                .create_file(Path::new(&temp).as_host())
                .map_err(ReplaceError::Io)?;
            out.write_all(&data[..data.len() / 2])
                .map_err(ReplaceError::Io)?;
            Err(ReplaceError::Io(io::Error::new(
                io::ErrorKind::StorageFull,
                "No space left on device",
            )))
        }
        fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
            self.0.read_file(path)
        }
        fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
            self.0.read_range(path, offset, len)
        }
        fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
            self.0.write_file(path, data)
        }
        fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            self.0.create_file(path)
        }
        fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            self.0.create_new_file(path)
        }
        fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            self.0.create_new_private_file(path)
        }
        fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
            self.0.open_file(path)
        }
        fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            self.0.open_file_for_write(path)
        }
        fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            self.0.open_file_for_append(path)
        }
        fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
            self.0.set_file_length(path, len)
        }
        fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
            self.0.rename(from, to)
        }
        fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
            self.0.copy(from, to)
        }
        fn remove_file(&self, path: &HostPath) -> io::Result<()> {
            self.0.remove_file(path)
        }
        fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
            self.0.remove_dir(path)
        }
        fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            self.0.metadata(path)
        }
        fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            self.0.symlink_metadata(path)
        }
        fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
            self.0.is_dir(path)
        }
        fn is_file(&self, path: &HostPath) -> io::Result<bool> {
            self.0.is_file(path)
        }
        fn set_permissions(
            &self,
            path: &HostPath,
            permissions: &FilePermissions,
        ) -> io::Result<()> {
            self.0.set_permissions(path, permissions)
        }
        fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
            self.0.read_dir(path)
        }
        fn create_dir(&self, path: &HostPath) -> io::Result<()> {
            self.0.create_dir(path)
        }
        fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
            self.0.create_dir_all(path)
        }
        fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
            self.0.canonicalize(path)
        }
        fn current_uid(&self) -> u32 {
            self.0.current_uid()
        }
        fn sudo_write(
            &self,
            path: &HostPath,
            data: &[u8],
            mode: Option<u32>,
            owner: Option<(u32, u32)>,
        ) -> io::Result<()> {
            self.0.sudo_write(path, data, mode, owner)
        }
        fn search_file(
            &self,
            path: &HostPath,
            pattern: &str,
            opts: &FileSearchOptions,
        ) -> io::Result<Vec<SearchMatch>> {
            default_search_file(&self.0, path, pattern, opts)
        }
        fn walk(
            &self,
            root: &HostPath,
            opts: &WalkOptions<'_>,
            cancel: &std::sync::atomic::AtomicBool,
            on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
        ) -> io::Result<()> {
            self.0.walk(root, opts, cancel, on_entry)
        }
    }
}
