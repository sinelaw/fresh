//! File Recovery Service
//!
//! Emacs-style recovery for the Fresh editor: modified buffers are written
//! to the recovery store every few seconds, kept there over a clean exit
//! (hot exit), and brought back the next time their workspace is shown —
//! whichever way the editor is launched. A crash leaves them there too.
//!
//! ## How it works
//!
//! 1. **One store** (see [`store`]), shared by every launch mode, so any
//!    editor showing a workspace finds its unsaved work. Each entry records
//!    the workspace it is the work of and the machine its file is on.
//! 2. **Each running editor holds a lock** and writes only under its own
//!    directory, so other editors leave its live buffers alone, and what it
//!    held becomes recoverable the moment it stops, however it stops.
//! 3. **Each buffer has its own entry**, with a random id and the file it
//!    is for recorded inside, so two buffers on one file never share one.
//! 4. **A save records itself in the entry** before writing the file
//!    ([`types::SaveIntent`]), so a crash on either side of the write is
//!    settled with one `stat`.
//!
//! ## Storage Format
//!
//! All recovery data uses a chunked format:
//! - For small files/new buffers: single chunk containing full content
//! - For large files: only modified regions stored as chunks

mod file_locks;
mod storage;
mod store;
// The on-disk record types live in `fresh-editor-core`: `model::buffer::save`
// writes them for in-place-write recovery and cannot depend on `services`.
pub use fresh_editor_core::recovery_types as types;

pub use file_locks::FileLock;
pub use storage::RecoveryStorage;
pub use store::{all_entries, entries_dir, entries_for_root};
pub use types::{
    generate_buffer_id, path_hash, ChunkMeta, ChunkedRecoveryData, ChunkedRecoveryIndex,
    HotExitEntry, InplaceWriteRecovery, OnDisk, RecoveryChunk, RecoveryEntry, RecoveryMetadata,
    RecoveryResult, SaveOutcome, SessionInfo, MAX_CHUNK_SIZE,
};

use crate::model::buffer::TextBuffer;
use crate::model::filesystem::Canonical;
use fresh_core::WindowId;
use fresh_editor_core::machine::Machine;
use std::collections::HashSet;
use std::io;
use std::path::{Path, PathBuf};
use store::Store;

/// Whose unsaved work a buffer's is: what its entry records, and what a
/// window is shown the work of.
#[derive(Debug, Clone, Copy)]
pub struct Home<'a> {
    /// The window's workspace, saved or not: while none is saved under this
    /// id, the next workspace on `root` takes its work ([`is_anothers`]).
    pub workspace: &'a WindowId,
    /// Whether it is saved. One that is not takes only work that has no
    /// workspace yet: that of a saved one stays its (`fresh FILE` on a file
    /// with unsaved work of one).
    pub saved: bool,
    pub root: &'a Path,
    pub machine: &'a Machine,
}

impl Home<'_> {
    /// The root as entries record it: canonicalized as workspace files are,
    /// so one root is one name.
    fn recorded_root(&self) -> PathBuf {
        self.root
            .canonical()
            .unwrap_or_else(|_| self.root.to_path_buf())
    }

    /// Whether work of the workspace `owner` becomes this one's when it is
    /// edited or opened in it.
    pub fn takes(&self, owner: Option<&WindowId>) -> bool {
        owner != Some(self.workspace) && (self.saved || owner.is_none())
    }

    /// Make the unsaved work kept in `entry` this workspace's, its content
    /// left as it is. Failing (logged), it stays whose it was.
    pub fn take(&self, entry: &HotExitEntry) {
        if let Err(e) = entry.set_home(self.workspace, &self.recorded_root(), self.machine) {
            tracing::warn!(
                "Could not make unsaved work {} that of workspace {}: {e}",
                entry.id(),
                self.workspace
            );
        }
    }
}

/// Whether work of the workspace `owner` is left to it by `asking`: it is
/// another one that is saved, so it shows its work when it is opened.
///
/// Work shown there all the same (`--no-restore`) stays the other's until it
/// is edited; work opened in any other way is made the window's
/// ([`Home::take`]).
pub fn is_anothers(owner: Option<&WindowId>, asking: &WindowId, saved: &HashSet<WindowId>) -> bool {
    owner.is_some_and(|owner| owner != asking && saved.contains(owner))
}

/// How an entry's content comes back ([`RecoveryService::restore`]),
/// decided in one place for whatever restores it: the editor's own buffers
/// and the workspace server's documents.
#[derive(Debug)]
pub enum Restore {
    /// The whole content, for its file's buffer (or a new one, with no file).
    Whole(Vec<u8>),
    /// Changes over its file as it is on disk (a large file's): only for
    /// that file's buffer.
    Chunks(Vec<RecoveryChunk>),
    /// Less than was written, and no file to fall back on: it is the only
    /// copy, so it comes back, said to be incomplete.
    Partial {
        content: Vec<u8>,
        found: usize,
        expected: usize,
    },
    /// Its file changed on disk since: the unsaved version comes back as a
    /// copy beside the file, never over the newer file.
    Copy {
        content: Vec<u8>,
        original_path: PathBuf,
    },
    /// Not restored: kept in the store for a later look. `changed_on_disk`
    /// names a file whose change on disk is the reason.
    Kept {
        why: String,
        changed_on_disk: Option<PathBuf>,
    },
}

/// What a buffer restored from an entry is given.
pub enum Content {
    /// The whole content.
    Whole(Vec<u8>),
    /// Changes to replay over the file it holds (a large file).
    Chunks(Vec<RecoveryChunk>),
}

/// An entry taken over to restore ([`RecoveryService::take`]).
pub struct Taken {
    /// The entry as it is now, held by this store's session.
    pub entry: RecoveryEntry,
    pub content: Content,
    /// The file it was written for changed on disk since: it comes back as
    /// an unnamed copy beside that file, never over it.
    pub copy_of: Option<PathBuf>,
    /// Less than was written came back (bytes found, of expected): the only
    /// copy, said to be incomplete.
    pub incomplete: Option<(usize, usize)>,
}

/// What [`RecoveryService::take`] made of an entry.
pub enum Taking {
    /// Taken, to restore (boxed: the entry is large beside the others).
    Taken(Box<Taken>),
    /// Not restored: given back for a later look, with why (said in the
    /// log), and the file whose change on disk is the reason, if that is it.
    Kept { changed_on_disk: Option<PathBuf> },
    /// Another editor or workspace took it first, or it could not be taken.
    Gone,
}

/// An unnamed buffer's unsaved work that no running editor holds
/// ([`RecoveryService::list_unnamed`]).
pub struct Unnamed {
    pub entry: RecoveryEntry,
    /// The start of its text; none when that can't be read.
    pub text: Option<String>,
    /// Where it is from: the file it is an unsaved copy of, else the folder
    /// it was last edited in; for one that can't be read, where it is kept.
    pub place: String,
}

/// Replace `buffer`'s content with `content`, and mark it modified: its
/// content is unsaved work again.
pub fn fill(buffer: &mut TextBuffer, content: Content) {
    match content {
        Content::Whole(bytes) => {
            let text = String::from_utf8_lossy(&bytes).into_owned();
            let total = buffer.total_bytes();
            buffer.delete(0..total);
            buffer.insert(0, &text);
        }
        Content::Chunks(chunks) => {
            // Deltas against what is on disk: replayed later offsets first,
            // so earlier ones don't shift them. As bytes: a chunk carries the
            // file's own bytes between nearby edits, which need not be UTF-8.
            for chunk in chunks.into_iter().rev() {
                if chunk.original_len > 0 {
                    buffer.delete(chunk.offset..chunk.offset + chunk.original_len);
                }
                buffer.insert_bytes(chunk.offset, chunk.content);
            }
        }
    }
    buffer.set_modified(true);
}

/// Configuration for the recovery service
#[derive(Debug, Clone)]
pub struct RecoveryConfig {
    /// Whether recovery is enabled
    pub enabled: bool,
}

impl Default for RecoveryConfig {
    fn default() -> Self {
        Self { enabled: true }
    }
}

/// The main recovery service: this editor's view of the recovery store.
#[derive(Debug)]
pub struct RecoveryService {
    /// `None` when recovery is off, or this editor could not take its lock
    /// (an unwritable store): without the lock, what it wrote would look
    /// abandoned to every other editor, so it writes nothing.
    store: Option<Store>,
}

impl RecoveryService {
    /// The service over the recovery store in `base_recovery_dir`.
    pub fn new(config: RecoveryConfig, base_recovery_dir: &Path) -> Self {
        let store = if config.enabled {
            match Store::open(base_recovery_dir) {
                Ok(store) => Some(store),
                Err(e) => {
                    tracing::warn!(
                        "Recovery is off: could not take a lock in {}: {}",
                        base_recovery_dir.display(),
                        e
                    );
                    None
                }
            }
        } else {
            None
        };
        Self { store }
    }

    /// Check if recovery is enabled
    pub fn is_enabled(&self) -> bool {
        self.store.is_some()
    }

    /// This editor's id in the store, while recovery is on.
    pub fn editor_id(&self) -> Option<&str> {
        self.store.as_ref().map(Store::editor_id)
    }

    /// A new entry id, for a buffer that has none yet or whose last entry
    /// was resolved (saved, discarded): an id is never reused, so a delete
    /// still on its way can't remove the next backup.
    pub fn new_entry_id() -> String {
        generate_buffer_id()
    }

    /// Write buffer content to entry `id`, for a buffer whose work is
    /// `home`'s, and return the handle the buffer keeps.
    #[allow(clippy::too_many_arguments)]
    pub fn save_buffer(
        &mut self,
        home: Home<'_>,
        id: &str,
        chunks: Vec<RecoveryChunk>,
        original: Option<(&Path, OnDisk)>,
        buffer_name: Option<&str>,
        line_count: Option<usize>,
        original_file_size: usize,
        final_size: usize,
    ) -> io::Result<Option<HotExitEntry>> {
        let Some(store) = self.store.as_mut() else {
            return Ok(None);
        };
        let storage = store.own_entry(id);
        let recorded = storage.read_metadata(id).ok().flatten();
        let owner = recorded.as_ref().and_then(|m| m.workspace_id.as_ref());
        // Another's work it does not take stays all that one's
        let its = owner == Some(home.workspace) || home.takes(owner);
        storage.save_recovery_owned(
            id,
            chunks,
            original,
            buffer_name,
            line_count,
            original_file_size,
            final_size,
            its.then_some(home.workspace),
            its.then(|| home.recorded_root()).as_deref(),
            its.then_some(home.machine),
        )?;
        Ok(Some(store.own_handle(id)))
    }

    /// Write `buffer`'s unsaved content to entry `id`, as `home`'s work, a
    /// buffer holding the file `original`, read or last saved as that version
    /// of it (none: an unnamed buffer,
    /// named `buffer_name` when it has a name), and make the buffer the one
    /// that entry backs. A large file's buffer writes only its changes to
    /// the file; an unnamed one, however large, its whole text. Returns whether it wrote: a large file with no changes, or
    /// content that could not be read (logged), writes nothing.
    pub fn back_up(
        &mut self,
        home: Home<'_>,
        id: &str,
        buffer: &mut TextBuffer,
        original: Option<(&Path, OnDisk)>,
        buffer_name: Option<&str>,
    ) -> io::Result<bool> {
        let line_count = buffer.line_count();
        let (chunks, original_size, final_size) = if buffer.is_large_file() && original.is_some() {
            let chunks = match buffer.get_recovery_chunks() {
                Ok(chunks) => chunks,
                Err(e) => {
                    tracing::warn!("Failed to read the changes for a recovery save: {}", e);
                    return Ok(false);
                }
            };
            if chunks.is_empty() {
                buffer.set_recovery_pending(false);
                return Ok(false);
            }
            let original_size = buffer.original_file_size().unwrap_or(0);
            (chunks, original_size, buffer.total_bytes())
        } else {
            let total_bytes = buffer.total_bytes();
            let content = match buffer.get_text_range_mut(0, total_bytes) {
                Ok(bytes) => bytes,
                Err(e) => {
                    tracing::warn!("Failed to get buffer content for recovery save: {}", e);
                    return Ok(false);
                }
            };
            (vec![RecoveryChunk::new(0, 0, content)], 0, total_bytes)
        };
        let handle = self.save_buffer(
            home,
            id,
            chunks,
            original,
            buffer_name,
            line_count,
            original_size,
            final_size,
        )?;
        match handle {
            Some(handle) => buffer.set_backed_by(handle),
            None => buffer.set_recovery_pending(false),
        }
        Ok(true)
    }

    /// Where this editor keeps entry `id`, so it can be deleted off the main
    /// loop ([`Self::delete_entry_dir`]).
    pub fn entry_dir(&self, id: &str) -> Option<PathBuf> {
        self.store.as_ref().map(|s| s.own_entry_dir(id))
    }

    /// Delete an entry this editor holds, given [`Self::entry_dir`].
    pub fn delete_entry_dir(dir: &Path) -> io::Result<()> {
        match std::fs::remove_dir_all(dir) {
            Err(e) if e.kind() != io::ErrorKind::NotFound => Err(e),
            _ => Ok(()),
        }
    }

    /// Let go of entry `id`: it stays as unsaved work, held by no editor,
    /// for whoever opens its buffer next. For a workspace closed with
    /// unsaved work.
    pub fn release(&mut self, id: &str) -> io::Result<()> {
        match &mut self.store {
            Some(store) => store.release(id),
            None => Ok(()),
        }
    }

    /// Let go of entry `id`, taken but not restored, and don't offer it
    /// again this session.
    pub fn give_back(&mut self, id: &str) -> io::Result<()> {
        match &mut self.store {
            Some(store) => store.give_back(id),
            None => Ok(()),
        }
    }

    /// The ids of the workspaces on `root`: those with a workspace file,
    /// and `open` — this editor's windows on it. What decides which of an
    /// earlier version's shared store's entries are that project's.
    pub fn known_workspace_ids(
        root: &Path,
        open: impl IntoIterator<Item = WindowId>,
    ) -> HashSet<WindowId> {
        let mut ids = crate::workspace::workspace_ids_for_root(root);
        ids.extend(open);
        ids
    }

    /// The unsaved work no running editor holds, newest first: that on
    /// `machine`, or anywhere (`None`). With `legacy` — a root and its
    /// [`Self::known_workspace_ids`] — also earlier versions' entries for it.
    pub fn list_recoverable(
        &self,
        legacy: Option<(&Path, &HashSet<WindowId>)>,
        machine: Option<&Machine>,
    ) -> Vec<RecoveryEntry> {
        let Some(store) = &self.store else {
            return Vec::new();
        };
        let mut entries = store.recoverable(legacy);
        if let Some(machine) = machine {
            entries.retain(|entry| entry.metadata.is_on(machine));
        }
        entries
    }

    /// The unsaved work no running editor holds that the workspace `asking`,
    /// at `root` on `machine`, shows when it is opened: its own, and what
    /// was last edited on its root that is no other saved workspace's
    /// ([`is_anothers`]). `everyones`: theirs as well. `open` are the
    /// workspaces on the root this editor has open, `saved` every saved one.
    pub fn list_for_workspace(
        &self,
        asking: &WindowId,
        root: &Path,
        machine: &Machine,
        open: impl IntoIterator<Item = WindowId>,
        saved: &HashSet<WindowId>,
        everyones: bool,
    ) -> Vec<RecoveryEntry> {
        let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
        let known = Self::known_workspace_ids(root, open);
        let mut entries = self.list_recoverable(Some((root, &known)), Some(machine));
        entries.retain(|entry| {
            let owner = entry.metadata.workspace_id.as_ref();
            owner == Some(asking)
                || (entry.metadata.root.as_deref() == Some(canonical.as_path())
                    && (everyones || !is_anothers(owner, asking, saved)))
        });
        entries
    }

    /// Every unnamed buffer's unsaved work no running editor holds, newest
    /// first: of any workspace, folder and machine, there or not any more.
    pub fn list_unnamed(&self) -> Vec<Unnamed> {
        let entries = self.store.iter().flat_map(Store::recoverable_anywhere);
        entries
            .filter(|entry| entry.metadata.original_path.is_none())
            .map(|entry| {
                let text = match self.load_recovery(&entry, None) {
                    Ok(RecoveryResult::Recovered { content, .. })
                    | Ok(RecoveryResult::RecoveredPartial { content, .. }) => {
                        let text = String::from_utf8_lossy(&content);
                        let line = text.lines().map(str::trim).find(|line| !line.is_empty());
                        Some(line.unwrap_or_default().chars().take(60).collect())
                    }
                    other => {
                        tracing::warn!("Unsaved work in {} can't be read: {other:?}", entry.id);
                        None
                    }
                };
                let place = match text {
                    Some(_) => {
                        let copy_of = entry.metadata.copy_of.as_deref();
                        copy_of.or(entry.metadata.root.as_deref())
                    }
                    None => entry.metadata_path.parent(),
                }
                .map(|place| place.display().to_string())
                .unwrap_or_default();
                Unnamed { entry, text, place }
            })
            .collect()
    }

    /// Take `entry` (from [`Self::list_recoverable`]) over for a buffer of
    /// this editor. Returns it as it now is, or `None` if another editor
    /// took it first.
    pub fn claim(&mut self, entry: &RecoveryEntry) -> io::Result<Option<RecoveryEntry>> {
        match self.store.as_mut() {
            Some(store) => store.claim(entry),
            None => Ok(None),
        }
    }

    /// Take this editor's lock on local file `path` (canonical), which it
    /// has open, or say which editor has it: one there may change it.
    pub fn lock_file(&mut self, path: &Path) -> FileLock {
        match self.store.as_mut() {
            Some(store) => store.files.acquire(path),
            None => FileLock::Ours,
        }
    }

    /// Let go of the locks on the files this editor no longer has open.
    pub fn keep_file_locks(&mut self, open: &HashSet<PathBuf>) {
        if let Some(store) = self.store.as_mut() {
            store.files.keep_only(open);
        }
    }

    /// End the session cleanly (call on normal editor shutdown): of the
    /// entries this editor holds, those in `keep` — buffers still holding
    /// unsaved work, for hot exit — stay as unsaved work no editor holds,
    /// and the rest are deleted: their buffers were saved, discarded or
    /// closed. Nothing any other editor holds or left is touched (issue
    /// #3189).
    pub fn end_session(&mut self, keep: &HashSet<String>) {
        if let Some(store) = self.store.take() {
            store.end(keep);
        }
    }

    /// Load recovery content for a specific entry
    ///
    /// For entries with original_file_size > 0, returns RecoveredChunks so the caller
    /// can apply chunks directly to the buffer (more efficient than full reconstruction).
    /// For new buffer entries (original_file_size == 0), the full content is in the chunks.
    /// `now`: the entry's file as it is on disk, for its text to go over (none:
    /// it is not to go over a file).
    pub fn load_recovery(
        &self,
        entry: &RecoveryEntry,
        now: Option<&OnDisk>,
    ) -> io::Result<RecoveryResult> {
        let storage = RecoveryStorage::with_dir(
            entry
                .metadata_path
                .parent()
                .unwrap_or(Path::new("."))
                .to_path_buf(),
        );
        // Check if we need the original file for reconstruction
        if entry.metadata.original_file_size > 0 {
            // Large file recovery - return chunks to apply on top of original
            if let Some(ref original_path) = entry.metadata.original_path {
                // Check if original file was modified since recovery was saved
                if now.is_some_and(|now| entry.original_changed(now)) {
                    return Ok(RecoveryResult::OriginalFileModified {
                        id: entry.id.clone(),
                        original_path: original_path.clone(),
                    });
                }

                if !now.is_some_and(OnDisk::exists) {
                    return Ok(RecoveryResult::Corrupted {
                        id: entry.id.clone(),
                        reason: format!(
                            "Original file not found: {}. Recovery requires the original file.",
                            original_path.display()
                        ),
                    });
                }

                // Load chunks and return them for direct application
                let chunked_data = storage.read_chunked_content(&entry.id)?.ok_or_else(|| {
                    io::Error::new(io::ErrorKind::NotFound, "Chunk content not found")
                })?;

                return Ok(RecoveryResult::RecoveredChunks {
                    original_path: original_path.clone(),
                    chunks: chunked_data.chunks,
                });
            } else {
                return Ok(RecoveryResult::Corrupted {
                    id: entry.id.clone(),
                    reason: "Recovery entry requires original file but path is not set".to_string(),
                });
            }
        }

        // New buffer or small file - chunk contains full content
        // For file-backed small files, check if the original was modified on disk
        if let (Some(original_path), Some(now)) = (&entry.metadata.original_path, now) {
            if entry.original_changed(now) {
                return Ok(RecoveryResult::OriginalFileModified {
                    id: entry.id.clone(),
                    original_path: original_path.clone(),
                });
            }
        }

        // Load the chunk data directly
        let chunked_data = storage
            .read_chunked_content(&entry.id)?
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "Chunk content not found"))?;

        // For original_file_size == 0, we expect exactly one chunk with offset=0
        if chunked_data.chunks.len() == 1 && chunked_data.chunks[0].offset == 0 {
            let content = chunked_data.chunks[0].content.clone();
            // The metadata recorded how big the buffer was. Checking it is
            // the difference between handing back the user's work and
            // handing back a prefix of it that looks just as complete.
            let expected = entry.metadata.content_size as usize;
            if content.len() < expected {
                return Ok(RecoveryResult::RecoveredPartial {
                    original_path: entry.metadata.original_path.clone(),
                    found: content.len(),
                    expected,
                    content,
                });
            }
            Ok(RecoveryResult::Recovered {
                original_path: entry.metadata.original_path.clone(),
                content,
            })
        } else {
            Ok(RecoveryResult::Corrupted {
                id: entry.id.clone(),
                reason: "Invalid recovery format: expected single chunk for new buffer".to_string(),
            })
        }
    }

    /// Take `entry` (from [`Self::list_recoverable`]) over and read how it
    /// comes back ([`Self::restore`]): the one decision every restore
    /// makes, the editor's and the workspace server's. `file`: the version
    /// of its file that its file's buffer holds, for the text to go into it,
    /// which changes over the file (a large file's) need; none, for an
    /// unnamed buffer's. What is not restored is given back.
    pub fn take(&mut self, entry: &RecoveryEntry, file: Option<&OnDisk>) -> Taking {
        let entry = match self.claim(entry) {
            Ok(Some(entry)) => entry,
            Ok(None) => return Taking::Gone,
            Err(e) => {
                tracing::warn!("Failed to take over recovery entry {}: {e}", entry.id);
                return Taking::Gone;
            }
        };
        let taken = |content, copy_of, incomplete| {
            Box::new(Taken {
                entry: entry.clone(),
                content,
                copy_of,
                incomplete,
            })
        };
        let (why, changed_on_disk) = match self.restore(&entry, file) {
            Restore::Whole(content) => {
                return Taking::Taken(taken(Content::Whole(content), None, None))
            }
            Restore::Chunks(chunks) if file.is_some() => {
                return Taking::Taken(taken(Content::Chunks(chunks), None, None))
            }
            Restore::Chunks(_) => ("changes to a file with no buffer for it".to_string(), None),
            Restore::Partial {
                content,
                found,
                expected,
            } => {
                tracing::warn!("Restored unsaved work incompletely: {found} of {expected} bytes");
                return Taking::Taken(taken(
                    Content::Whole(content),
                    None,
                    Some((found, expected)),
                ));
            }
            Restore::Copy {
                content,
                original_path,
            } => {
                tracing::info!(
                    "{} changed on disk since its unsaved changes were kept; restoring them as \
                     a copy",
                    original_path.display()
                );
                return Taking::Taken(taken(Content::Whole(content), Some(original_path), None));
            }
            Restore::Kept {
                why,
                changed_on_disk,
            } => (why, changed_on_disk),
        };
        self.give_back_taken(&entry.id, &why);
        Taking::Kept { changed_on_disk }
    }

    /// Give back entry `id`, taken but not restored because of `why`.
    pub fn give_back_taken(&mut self, id: &str, why: &str) {
        tracing::warn!("Unsaved work in {id} not restored: {why}");
        if let Err(e) = self.give_back(id) {
            tracing::warn!("Failed to put back recovery entry {id}: {e}");
        }
    }

    /// How `entry` (one this editor claimed) comes back: whole, as changes
    /// over its file, as an incomplete only copy, as a copy beside a file
    /// that changed since, or not at all for now. `file`: see [`Self::take`].
    pub fn restore(&self, entry: &RecoveryEntry, file: Option<&OnDisk>) -> Restore {
        match self.load_recovery(entry, file) {
            Ok(RecoveryResult::Recovered { content, .. }) => Restore::Whole(content),
            Ok(RecoveryResult::RecoveredChunks { chunks, .. }) => Restore::Chunks(chunks),
            // A short read must never replace a file's contents: the next
            // save would write the truncation over the real file. With no
            // file it is the only copy, so it comes back — loudly.
            Ok(RecoveryResult::RecoveredPartial {
                content,
                expected,
                found,
                original_path,
            }) => match original_path {
                Some(_) => Restore::Kept {
                    why: format!(
                        "it holds {found} of {expected} bytes, so the file on disk is the \
                         better copy"
                    ),
                    changed_on_disk: None,
                },
                None => Restore::Partial {
                    content,
                    found,
                    expected,
                },
            },
            // The file changed since: its unsaved version comes back beside
            // it, never over the newer file.
            Ok(RecoveryResult::OriginalFileModified { original_path, .. })
                if entry.metadata.original_file_size == 0 =>
            {
                match self.load_recovery(entry, None) {
                    Ok(RecoveryResult::Recovered { content, .. }) => Restore::Copy {
                        content,
                        original_path,
                    },
                    other => Restore::Kept {
                        why: format!("its copy could not be read: {other:?}"),
                        changed_on_disk: None,
                    },
                }
            }
            // Deltas against a file that changed, or an entry that can't be
            // read: kept for a later look.
            Ok(other) => Restore::Kept {
                changed_on_disk: match &other {
                    RecoveryResult::OriginalFileModified { original_path, .. } => {
                        Some(original_path.clone())
                    }
                    _ => None,
                },
                why: format!("{other:?}"),
            },
            Err(e) => Restore::Kept {
                why: format!("it could not be read: {e}"),
                changed_on_disk: None,
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::Canonical;
    use tempfile::TempDir;

    fn service(base: &TempDir) -> RecoveryService {
        RecoveryService::new(RecoveryConfig::default(), base.path())
    }

    fn project(base: &TempDir) -> PathBuf {
        let root = base.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        root
    }

    static WORKSPACE: std::sync::OnceLock<WindowId> = std::sync::OnceLock::new();

    /// The work of a workspace on `root`, on this computer.
    fn on(root: &Path) -> Home<'_> {
        Home {
            workspace: WORKSPACE.get_or_init(|| WindowId::from_string("ws")),
            saved: true,
            root,
            machine: &Machine::ThisComputer,
        }
    }

    /// Back up `text` for a buffer in a window on `root`; returns its handle.
    fn back_up(
        service: &mut RecoveryService,
        root: &Path,
        path: Option<&Path>,
        text: &[u8],
    ) -> HotExitEntry {
        let id = RecoveryService::new_entry_id();
        let chunks = vec![RecoveryChunk::new(0, 0, text.to_vec())];
        let original = path.map(|path| (path, OnDisk::local(path)));
        service
            .save_buffer(
                on(root),
                &id,
                chunks,
                original,
                None,
                Some(1),
                0,
                text.len(),
            )
            .unwrap()
            .unwrap()
    }

    /// Everything recoverable on this machine: the store is one for every
    /// root, and each test has its own.
    fn recoverable(service: &RecoveryService, _root: &Path) -> Vec<RecoveryEntry> {
        service.list_recoverable(None, Some(&Machine::ThisComputer))
    }

    // The crash tests below stop a save between its steps — record the save
    // in the entry, write the file, delete the entry — and drop the editor
    // without ending its session, as a crash would; the next editor over
    // the store is the next launch.

    /// Crash after the write, before the delete (issue #3626's entry, left
    /// by a crash instead of a missing delete): the content is in the file,
    /// so the entry must not come back as an unsaved buffer, and is cleared
    /// away.
    #[test]
    fn crash_after_the_save_wrote_leaves_nothing_to_recover() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let target = root.join("input-23.txt");
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, None, b"footnotes");
            assert!(entry.begin_save(&target, 9).unwrap());
            std::fs::write(&target, b"footnotes").unwrap();
        }

        let next = service(&base);
        assert!(recoverable(&next, &root).is_empty());
        assert!(recoverable(&next, &root).is_empty());
    }

    /// The same for a save over an existing file: it changed, so the save
    /// wrote it.
    #[test]
    fn crash_after_saving_over_a_file_leaves_nothing_to_recover() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let target = root.join("notes.txt");
        std::fs::write(&target, b"old").unwrap();
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, Some(&target), b"new text");
            assert!(entry.begin_save(&target, 8).unwrap());
            std::fs::write(&target, b"new text").unwrap();
        }

        assert!(recoverable(&service(&base), &root).is_empty());
    }

    /// Crash after recording the save, before the write: nothing reached the
    /// file, so the entry is the only copy of the work and comes back, with
    /// the record cleared so that a later change to the file — by anyone —
    /// can't read as that save having happened.
    #[test]
    fn crash_before_the_save_wrote_keeps_the_unsaved_work() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let target = root.join("input-23.txt");
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, None, b"footnotes");
            assert!(entry.begin_save(&target, 9).unwrap());
        }

        let next = service(&base);
        let entries = recoverable(&next, &root);
        assert_eq!(entries.len(), 1);
        assert!(entries[0].metadata.saving.is_none());
        assert!(matches!(
            next.load_recovery(&entries[0], None).unwrap(),
            RecoveryResult::Recovered { content, .. } if content == b"footnotes"
        ));
        std::fs::write(&target, b"someone else's").unwrap();
        assert_eq!(recoverable(&next, &root).len(), 1);
    }

    /// Crash during a save that writes the file in place (one owned by
    /// someone else, or with hard links): the file is torn, holding only the
    /// start of what the save was writing. It changed, but not to what the
    /// save writes, so the entry is still the unsaved work.
    #[test]
    fn crash_during_an_in_place_write_keeps_the_unsaved_work() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let target = root.join("notes.txt");
        std::fs::write(&target, b"old content").unwrap();
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, Some(&target), b"new content!");
            assert!(entry.begin_save(&target, 12).unwrap());
            // Truncated, then cut off part-way through the new content
            std::fs::write(&target, b"new co").unwrap();
        }

        let next = service(&base);
        assert_eq!(recoverable(&next, &root).len(), 1);
        assert_eq!(recoverable(&next, &root).len(), 1);
    }

    /// A recovery write after a save was recorded is newer content than that
    /// save wrote, so it clears the record: the entry is unsaved work again,
    /// whatever the file does next.
    #[test]
    fn a_recovery_write_clears_a_recorded_save() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let target = root.join("input-23.txt");
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, None, b"first");
            assert!(entry.begin_save(&target, 5).unwrap());
            let chunks = vec![RecoveryChunk::new(0, 0, b"second".to_vec())];
            crashed
                .save_buffer(on(&root), entry.id(), chunks, None, None, Some(1), 0, 6)
                .unwrap();
        }

        std::fs::write(&target, b"first").unwrap();
        let entries = recoverable(&service(&base), &root);
        assert_eq!(entries.len(), 1);
        assert!(entries[0].metadata.saving.is_none());
    }

    /// Issue #3189: a clean exit deletes only what this editor held and
    /// resolved. Unsaved work it keeps survives as anyone's; work another
    /// editor holds, or left, is never touched — however old it is.
    #[test]
    fn a_clean_exit_deletes_only_what_it_held_and_resolved() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let mut other = service(&base);
        back_up(&mut other, &root, None, b"another editor's");
        let mut left = service(&base);
        back_up(&mut left, &root, None, b"left by a crash");
        drop(left);

        let mut this = service(&base);
        let kept = back_up(&mut this, &root, None, b"still unsaved");
        back_up(&mut this, &root, None, b"saved since");
        this.end_session(&HashSet::from([kept.id().to_string()]));

        let mut texts: Vec<Vec<u8>> = recoverable(&service(&base), &root)
            .iter()
            .map(|e| match service(&base).load_recovery(e, None).unwrap() {
                RecoveryResult::Recovered { content, .. } => content,
                other => panic!("{other:?}"),
            })
            .collect();
        texts.sort();
        assert_eq!(
            texts,
            [b"left by a crash".to_vec(), b"still unsaved".to_vec()]
        );
        drop(other);
        assert_eq!(recoverable(&service(&base), &root).len(), 3);
    }

    /// An entry records the workspace it was last edited in, and the root,
    /// canonicalized: where its work is offered when that workspace is not
    /// saved.
    #[test]
    fn an_entry_records_the_workspace_and_root_it_was_edited_in() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let mut crashed = service(&base);
        back_up(&mut crashed, &root, None, b"x");
        drop(crashed);
        let entry = recoverable(&service(&base), &root).remove(0);
        assert_eq!(entry.metadata.root, Some(root.canonical().unwrap()));
        assert_eq!(entry.metadata.workspace_id.as_ref(), WORKSPACE.get());
    }

    /// An entry is restored only on its own machine, whose paths alone name
    /// its file. Two that are displayed alike (one address behind two jump
    /// hosts) are two machines.
    #[test]
    fn entries_of_two_machines_stay_apart() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let behind = |jump: &str| Machine::Ssh {
            user: None,
            host: "10.0.0.5".into(),
            port: None,
            extra_args: vec!["-J".into(), jump.into()],
        };
        let (one, two) = (behind("one"), behind("two"));
        let mut crashed = service(&base);
        let home = Home {
            machine: &one,
            ..on(&root)
        };
        let chunks = vec![RecoveryChunk::new(0, 0, b"remote".to_vec())];
        let there = OnDisk::new(Some(std::time::SystemTime::now()), Some(3));
        let file = Some((Path::new("/srv/app.txt"), there));
        crashed
            .save_buffer(home, "r", chunks, file, None, Some(1), 0, 6)
            .unwrap();
        drop(crashed);

        let next = service(&base);
        assert!(recoverable(&next, &root).is_empty());
        assert!(next.list_recoverable(None, Some(&two)).is_empty());
        let remote = next.list_recoverable(None, Some(&one));
        assert_eq!(remote.len(), 1);
        // A version that reads no machine must not take it for a local file's
        assert_eq!(remote[0].metadata.original_mtime, None);
        assert!(remote[0].metadata.remote);
        assert_eq!(remote[0].metadata.original, Some(there));
        // Its file there changed since
        let now = OnDisk::new(Some(std::time::SystemTime::UNIX_EPOCH), Some(3));
        assert!(remote[0].original_changed(&now));
        assert!(!remote[0].original_changed(&there));
    }

    /// What an entry records of its file is the version its text was made
    /// from, not the file as it was when the text was last written.
    #[test]
    fn text_typed_after_its_file_changed_comes_back_as_a_copy() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let file = root.join("a.txt");
        std::fs::write(&file, "mine").unwrap();
        let read = OnDisk::local(&file);
        let mut buffer = TextBuffer::from_str_test("mine, edited");
        let mut crashed = service(&base);
        std::fs::write(&file, "theirs, newer").unwrap();
        crashed
            .back_up(on(&root), "e", &mut buffer, Some((&file, read)), None)
            .unwrap();
        drop(crashed);

        let mut next = service(&base);
        let entry = recoverable(&next, &root).remove(0);
        let Taking::Taken(taken) = next.take(&entry, Some(&OnDisk::local(&file))) else {
            panic!("not restored");
        };
        assert_eq!(taken.copy_of.as_deref(), Some(file.as_path()));
        assert!(matches!(taken.content, Content::Whole(text) if text == b"mine, edited"));
    }

    /// An unnamed buffer has no file to keep only the changes to: however
    /// large, its whole text is kept.
    #[test]
    fn a_large_unnamed_buffer_is_kept_whole() {
        use crate::model::filesystem::StdFileSystem;
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let piped = root.join("piped");
        std::fs::write(&piped, "0123456789\n".repeat(100)).unwrap();
        let mut buffer =
            TextBuffer::load_from_file_for_editing(&piped, 100, std::sync::Arc::new(StdFileSystem))
                .unwrap();
        assert!(buffer.is_large_file());
        buffer.insert(0, "EDIT ");
        service(&base)
            .back_up(on(&root), "e", &mut buffer, None, None)
            .unwrap();
        std::fs::remove_file(&piped).unwrap();

        let next = service(&base);
        let kept = next.list_unnamed();
        assert_eq!(kept.len(), 1);
        assert_eq!(kept[0].text.as_deref(), Some("EDIT 0123456789"));
        assert!(matches!(
            next.load_recovery(&kept[0].entry, None).unwrap(),
            RecoveryResult::Recovered { content, .. } if content.len() == 5 + 1100
        ));
    }

    /// Unnamed text that can't be put together is listed all the same, with
    /// where it is kept: an earlier version kept only the changes of a large
    /// unnamed buffer.
    #[test]
    fn unreadable_unnamed_text_is_listed() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let mut crashed = service(&base);
        let chunks = vec![RecoveryChunk::new(0, 0, b"EDIT".to_vec())];
        crashed
            .save_buffer(on(&root), "large", chunks, None, None, Some(1), 1000, 1004)
            .unwrap();
        drop(crashed);

        let kept = service(&base).list_unnamed();
        assert_eq!(kept.len(), 1);
        assert_eq!(kept[0].text, None);
        let place = kept[0].entry.metadata_path.parent().unwrap();
        assert_eq!(kept[0].place, place.display().to_string());
    }

    /// An entry of a version that recorded a machine as displayed is still
    /// found on it.
    #[test]
    fn an_earlier_versions_remote_entry_is_found() {
        let mut metadata = RecoveryMetadata::new(None, None, 0, None, None, 0, 0, None);
        assert!(metadata.is_on(&Machine::ThisComputer));
        metadata.remote = true;
        metadata.host = Some("me@far:2222".into());
        let far = |port| Machine::Ssh {
            user: Some("me".into()),
            host: "far".into(),
            port,
            extra_args: Vec::new(),
        };
        assert!(metadata.is_on(&far(Some(2222))));
        assert!(!metadata.is_on(&far(None)));
        assert!(!metadata.is_on(&Machine::ThisComputer));
        metadata.host = None;
        assert!(!metadata.is_on(&Machine::LocalAgent));
    }

    #[test]
    fn test_disabled_service() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let mut service = RecoveryService::new(RecoveryConfig { enabled: false }, base.path());
        assert!(!service.is_enabled());
        let chunks = vec![RecoveryChunk::new(0, 0, b"content".to_vec())];
        assert!(service
            .save_buffer(on(&root), "test", chunks, None, None, None, 0, 7)
            .unwrap()
            .is_none());
        assert!(!base.path().join("entries").exists());
    }

    #[test]
    fn test_load_recovery_returns_chunks_for_large_files() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let original_content = b"Hello, this is the original content!";
        let original_path = root.join("original.txt");
        std::fs::write(&original_path, original_content).unwrap();
        {
            let mut crashed = service(&base);
            // Chunk: insert "PREFIX: " at offset 0
            let chunks = vec![RecoveryChunk::new(0, 0, b"PREFIX: ".to_vec())];
            crashed
                .save_buffer(
                    on(&root),
                    "big",
                    chunks,
                    Some((&original_path, OnDisk::local(&original_path))),
                    None,
                    Some(1),
                    original_content.len(), // original_file_size > 0
                    original_content.len() + 8,
                )
                .unwrap();
        }

        let next = service(&base);
        let entries = recoverable(&next, &root);
        assert_eq!(entries.len(), 1);
        match next
            .load_recovery(&entries[0], Some(&OnDisk::local(&original_path)))
            .unwrap()
        {
            RecoveryResult::RecoveredChunks {
                original_path: path,
                chunks,
            } => {
                assert_eq!(path, original_path);
                assert_eq!(chunks.len(), 1);
                assert_eq!(chunks[0].offset, 0);
                assert_eq!(chunks[0].original_len, 0);
                assert_eq!(chunks[0].content, b"PREFIX: ");
            }
            other => panic!("Expected RecoveredChunks result, got {other:?}"),
        }
    }

    /// A chunk file shorter than the metadata says must not come back as if
    /// it were the whole buffer.
    ///
    /// Each recovery file is written with its own atomic rename, so a crash
    /// can leave a chunk that is in place but incomplete. The sizes to check
    /// it against are right there in the metadata; without that check the
    /// editor hands back a buffer that looks like the user's unsaved work
    /// minus the end, with nothing saying so, and the next save writes that
    /// over the real thing.
    #[test]
    fn a_truncated_chunk_is_not_reported_as_whole_content() {
        let base = TempDir::new().unwrap();
        let root = project(&base);
        let content = b"COMPLETE-UNSAVED-WORK".to_vec();
        {
            let mut crashed = service(&base);
            let entry = back_up(&mut crashed, &root, None, &content);
            // Truncate the chunk on disk, leaving the metadata's sizes intact.
            let chunk_path = crashed
                .entry_dir(entry.id())
                .unwrap()
                .join(format!("{}.chunk.0", entry.id()));
            let whole = std::fs::read(&chunk_path).unwrap();
            assert_eq!(whole, content, "the chunk holds the content verbatim");
            std::fs::write(&chunk_path, &whole[..8]).unwrap();
        }

        let next = service(&base);
        let entry = recoverable(&next, &root)
            .pop()
            .expect("a truncated entry is still listed");
        match next.load_recovery(&entry, None).unwrap() {
            RecoveryResult::Recovered { content: got, .. } => panic!(
                "silently returned {} of {} bytes as a complete recovery: {:?}",
                got.len(),
                content.len(),
                String::from_utf8_lossy(&got)
            ),
            other => {
                let text = format!("{other:?}");
                assert!(
                    text.contains('8') && text.contains(&content.len().to_string()),
                    "the result should say how much was found against how much \
                     was expected, got: {text}"
                );
            }
        }
    }
}
