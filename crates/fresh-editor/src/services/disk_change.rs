//! Whether a file changed on disk since a buffer of it was loaded or last
//! saved: what the editor's windows and the workspace server's documents
//! both ask, and answer the same way.

use crate::model::buffer::TextBuffer;
use crate::model::filesystem::FileSystem;
use fresh_editor_core::model::host_path::AsHostPath;
use std::path::Path;
use std::time::SystemTime;

/// Whether `path` changed on disk since `recorded`, the mtime its load or
/// last save (by one of `buffers`) left. Returns the file's current mtime if
/// so.
///
/// Any mtime difference counts, not only a newer one: a replacement file
/// can carry an *older* timestamp (`cp -p`, `rsync -t`, `tar x`, `mv` of an
/// older file) and is still someone else's content (issue #3346) — unless
/// the file still holds exactly what was saved there
/// ([`holds_what_was_saved`]), when only the timestamp moved; or the mtime
/// is the one an own save left when it failed part-way through writing the
/// file in place ([`torn_by_own_write`]), which changed the file but is no
/// one else's change.
pub fn changed_since(
    fs: &dyn FileSystem,
    path: &Path,
    recorded: SystemTime,
    buffers: &[&TextBuffer],
    large_file_threshold: u64,
) -> Option<SystemTime> {
    let metadata = fs.metadata(path.as_host()).ok()?;
    let current_mtime = metadata.modified?;
    (current_mtime != recorded
        && !torn_by_own_write(buffers, path, current_mtime)
        && !holds_what_was_saved(fs, buffers, path, metadata.size, large_file_threshold))
    .then_some(current_mtime)
}

/// Whether `path` was last written by a save of one of `buffers` that
/// failed part-way through writing it in place ([`TextBuffer::torn_write`]),
/// and hasn't changed since: its mtime is still `mtime`, the one that write
/// left.
///
/// No mtime is recorded for a failed save, so without this the file's own
/// torn write reads as someone else's change: the poll's "changed on disk"
/// replaced the save's error, Ctrl+S asked about overwriting it, and the
/// quit prompt blamed an outside writer. A later change by anyone else
/// moves the mtime on, and counts again.
pub fn torn_by_own_write(buffers: &[&TextBuffer], path: &Path, mtime: SystemTime) -> bool {
    buffers
        .iter()
        .any(|b| b.torn_write() == Some((path, mtime)))
}

/// Whether `path`, whose mtime no longer matches the one recorded, still
/// holds exactly the bytes its buffer among `buffers` last saved.
///
/// On a network filesystem the mtime read right after our own write can
/// differ from one read later, with no one else touching the file: the
/// client's cached attributes give way to the server's, and a skewed server
/// clock stamps something else (issue #3380). Telling that from a real
/// change takes the content: the file's SHA-256, computed where it lives
/// ([`FileSystem::content_digest`] — on a remote host, by the agent, so the
/// file isn't downloaded), compared with the digest of what the save wrote
/// ([`TextBuffer::saved_content`]). Only for a buffer that saved itself, at
/// or below `large_file_threshold`, and only when the size matches, so a
/// real change almost never costs a hash; and a mismatch is remembered (the
/// caller forgets the saved content), so it costs one at most. A revert or
/// reload makes a new buffer, which saved nothing.
pub fn holds_what_was_saved(
    fs: &dyn FileSystem,
    buffers: &[&TextBuffer],
    path: &Path,
    size: u64,
    large_file_threshold: u64,
) -> bool {
    let Some(saved) = buffers
        .iter()
        .find(|b| b.file_path() == Some(path))
        .and_then(|b| b.saved_content())
    else {
        return false;
    };
    if saved.size != size || size > large_file_threshold {
        return false;
    }
    fs.content_digest(path.as_host())
        .is_ok_and(|digest| digest == saved)
}
