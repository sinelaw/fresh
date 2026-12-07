//! A file whose mtime moves without its content changing is not "changed on
//! disk" (issue #3380).
//!
//! On NFS or SMB, the mtime read straight after our own save can differ from
//! the one read later: the client's cached attributes are revalidated
//! against the server's, and with clock skew between the two they disagree.
//! Nobody else touched the file, but since #3346 any mtime difference counts
//! as a change, so auto-save, Save All and Save and Quit refused to write it
//! ("Not saved, changed on disk"), and a clean buffer auto-reverted.
//!
//! The filesystem double here reproduces exactly that: once "revalidated",
//! it reports the file's mtime shifted by a few seconds, content untouched.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::model::filesystem::Canonical;
use fresh::model::filesystem::{
    ContentDigest, DirEntry, FileMetadata, FilePermissions, FileReader, FileSystem, FileWriter,
    StdFileSystem,
};
use fresh_editor_core::model::host_path::{AsHostPath, HostPath, HostPathBuf};
use std::io;
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tempfile::TempDir;

/// A local filesystem whose reported mtimes are shifted by `skew` once it
/// is set, as a network filesystem's are when a client's cached attributes
/// give way to a skewed server's.
struct SkewedClockFileSystem {
    inner: Arc<dyn FileSystem>,
    skew: Mutex<Duration>,
    /// How many times `notes.txt` was read whole. On a remote filesystem
    /// each is a download of the file.
    notes_reads: AtomicUsize,
    /// How many times `notes.txt` was hashed where it lives. On a remote
    /// filesystem only the digest crosses the network.
    notes_digests: AtomicUsize,
}

impl SkewedClockFileSystem {
    fn skewed(&self, mut meta: FileMetadata) -> FileMetadata {
        let skew = *self.skew.lock().unwrap();
        meta.modified = meta.modified.map(|m| m + skew);
        meta
    }
}

impl FileSystem for SkewedClockFileSystem {
    /// This fake injects faults, not path semantics: the filesystem it
    /// wraps decides how paths read.
    fn style(&self) -> fresh_editor_core::model::host_path::PathStyle {
        self.inner.style()
    }
    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
        let path = path.as_path();
        if path.file_name().is_some_and(|name| name == "notes.txt") {
            self.notes_reads.fetch_add(1, Ordering::SeqCst);
        }
        self.inner.read_file(path.as_host())
    }
    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
        let path = path.as_path();
        self.inner.read_range(path.as_host(), offset, len)
    }
    fn content_digest(&self, path: &HostPath) -> io::Result<ContentDigest> {
        let path = path.as_path();
        if path.file_name().is_some_and(|name| name == "notes.txt") {
            self.notes_digests.fetch_add(1, Ordering::SeqCst);
        }
        self.inner.content_digest(path.as_host())
    }
    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
        let path = path.as_path();
        self.inner.write_file(path.as_host(), data)
    }
    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        self.inner.create_new_file(path.as_host())
    }
    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        self.inner.create_new_private_file(path.as_host())
    }
    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        self.inner.create_file(path.as_host())
    }
    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        let path = path.as_path();
        self.inner.open_file(path.as_host())
    }
    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        self.inner.open_file_for_write(path.as_host())
    }
    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        self.inner.open_file_for_append(path.as_host())
    }
    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
        let path = path.as_path();
        self.inner.set_file_length(path.as_host(), len)
    }
    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
        let from = from.as_path();
        let to = to.as_path();
        self.inner.rename(from.as_host(), to.as_host())
    }
    fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
        let from = from.as_path();
        let to = to.as_path();
        self.inner.copy(from.as_host(), to.as_host())
    }
    fn remove_file(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        self.inner.remove_file(path.as_host())
    }
    fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        self.inner.remove_dir(path.as_host())
    }
    fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path = path.as_path();
        self.inner.metadata(path.as_host()).map(|m| self.skewed(m))
    }
    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path = path.as_path();
        self.inner
            .symlink_metadata(path.as_host())
            .map(|m| self.skewed(m))
    }
    fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
        let path = path.as_path();
        self.inner.is_dir(path.as_host())
    }
    fn is_file(&self, path: &HostPath) -> io::Result<bool> {
        let path = path.as_path();
        self.inner.is_file(path.as_host())
    }
    fn set_permissions(&self, path: &HostPath, permissions: &FilePermissions) -> io::Result<()> {
        let path = path.as_path();
        self.inner.set_permissions(path.as_host(), permissions)
    }
    fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
        let path = path.as_path();
        self.inner.read_dir(path.as_host())
    }
    fn create_dir(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        self.inner.create_dir(path.as_host())
    }
    fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        self.inner.create_dir_all(path.as_host())
    }
    fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
        let path = path.as_path();
        self.inner.canonicalize(path.as_host())
    }
    fn current_uid(&self) -> u32 {
        self.inner.current_uid()
    }
    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        let path = path.as_path();
        self.inner.sudo_write(path.as_host(), data, mode, owner)
    }
    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &fresh::model::filesystem::FileSearchOptions,
    ) -> io::Result<Vec<fresh::model::filesystem::SearchMatch>> {
        let path = path.as_path();
        fresh::model::filesystem::default_search_file(&*self.inner, path.as_host(), pattern, opts)
    }
    fn walk(
        &self,
        root: &HostPath,
        opts: &fresh::model::filesystem::WalkOptions<'_>,
        cancel: &std::sync::atomic::AtomicBool,
        on_entry: &mut dyn FnMut(fresh::model::filesystem::WalkEntry<'_>) -> bool,
    ) -> io::Result<()> {
        let root = root.as_path();
        self.inner.walk(root.as_host(), opts, cancel, on_entry)
    }
}

/// `notes.txt` opened, edited and saved with Ctrl+S; then the filesystem
/// starts reporting its mtime 5s off, and the buffer is edited again.
fn saved_then_skewed() -> (
    EditorTestHarness,
    TempDir,
    PathBuf,
    Arc<SkewedClockFileSystem>,
) {
    let (mut harness, dir, file, fs) = saved_then_skewed_clean();
    harness.type_text("second ").unwrap();
    harness.render().unwrap();
    (harness, dir, file, fs)
}

/// The same, left clean after the save.
fn saved_then_skewed_clean() -> (
    EditorTestHarness,
    TempDir,
    PathBuf,
    Arc<SkewedClockFileSystem>,
) {
    let dir = TempDir::new().unwrap();
    let file = dir.path().join("notes.txt");
    std::fs::write(&file, "original\n").unwrap();
    let fs = Arc::new(SkewedClockFileSystem {
        inner: Arc::new(StdFileSystem),
        skew: Mutex::new(Duration::ZERO),
        notes_reads: AtomicUsize::new(0),
        notes_digests: AtomicUsize::new(0),
    });
    let mut harness = EditorTestHarness::create(
        160,
        24,
        HarnessOptions::new()
            .with_config(Config::default())
            .with_filesystem(fs.clone())
            .with_working_dir(dir.path().to_path_buf()),
    )
    .unwrap();
    harness.open_file(&file).unwrap();
    harness.type_text("first ").unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "first original\n");

    *fs.skew.lock().unwrap() = Duration::from_secs(5);
    (harness, dir, file, fs)
}

fn save_all(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Save All").unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Save All");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
}

/// The mtime moved, the content is what we saved: Save All writes it.
#[test]
fn save_all_writes_a_file_whose_mtime_only_drifted() {
    let (mut harness, _dir, file, _fs) = saved_then_skewed();

    save_all(&mut harness);

    let status = harness.get_status_bar();
    assert!(
        !status.contains("changed on disk"),
        "nothing changed the file; status was {status:?}"
    );
    assert_eq!(
        std::fs::read_to_string(&file).unwrap(),
        "first second original\n"
    );
}

/// Ctrl+S doesn't ask about overwriting a change that isn't one.
#[test]
fn save_does_not_ask_about_a_file_whose_mtime_only_drifted() {
    let (mut harness, _dir, file, _fs) = saved_then_skewed();

    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness.assert_screen_not_contains("File Changed on Disk");
    assert_eq!(
        std::fs::read_to_string(&file).unwrap(),
        "first second original\n"
    );
}

/// The check still catches a real change, even one that keeps the file's
/// size and lands under the same skewed clock.
#[test]
fn a_real_change_of_the_same_size_is_still_caught() {
    let (mut harness, _dir, file, _fs) = saved_then_skewed();
    std::fs::write(&file, "FIRST ORIGINAL\n").unwrap();

    save_all(&mut harness);

    harness.assert_screen_contains("Not saved, changed on disk: notes.txt");
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "FIRST ORIGINAL\n");
}

/// A clean buffer is not auto-reverted over a drifted mtime: reloading the
/// same bytes looked harmless but threw away the undo history.
#[test]
fn the_file_poll_does_not_reload_a_file_whose_mtime_only_drifted() {
    let (mut harness, dir, _file, _fs) = saved_then_skewed_clean();
    // A second file in a split of its own, whose reload shows when a poll
    // has run over both.
    let other = dir.path().join("other.txt");
    std::fs::write(&other, "other\n").unwrap();
    harness.open_file(&other).unwrap();
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Split Vertical").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.open_file(&dir.path().join("notes.txt")).unwrap();
    harness.render().unwrap();

    std::fs::write(&other, "reloaded\n").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("reloaded"))
        .unwrap();

    // The edit before the save can still be undone.
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("first original");
}

/// Saving doesn't read the file back to learn what it holds: on a remote
/// filesystem that downloaded the whole file after every Ctrl+S and every
/// auto-save. What the save wrote is known from the save itself.
#[test]
fn saving_does_not_read_the_file_back() {
    let (mut harness, _dir, file, fs) = saved_then_skewed();
    // No drift this time, which the save's own check would read the file
    // to tell apart.
    *fs.skew.lock().unwrap() = Duration::ZERO;
    fs.notes_reads.store(0, Ordering::SeqCst);

    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        std::fs::read_to_string(&file).unwrap(),
        "first second original\n"
    );
    assert_eq!(fs.notes_reads.load(Ordering::SeqCst), 0);
}

/// A same-size change under a modified buffer is hashed once to tell it
/// from a moved timestamp, not again on every poll after: once the file is
/// known to hold something else, what was saved is no longer compared. And
/// never read whole to do it.
#[test]
fn a_same_size_change_is_hashed_once_not_on_every_poll() {
    let (mut harness, dir, file, fs) = saved_then_skewed();
    // A second file in a split of its own, whose reload shows when a poll
    // has run over both.
    let other = dir.path().join("other.txt");
    std::fs::write(&other, "other\n").unwrap();
    harness.open_file(&other).unwrap();
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Split Vertical").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.open_file(&file).unwrap();
    // Wide enough for the poll's "File <full path> changed on disk (...)"
    // whole, however long the temp dir's path (macOS, Windows).
    let path_len = file.canonical().unwrap().display().to_string().len() as u16;
    harness.resize(160 + path_len, 24).unwrap();
    harness.render().unwrap();
    fs.notes_reads.store(0, Ordering::SeqCst);
    fs.notes_digests.store(0, Ordering::SeqCst);

    std::fs::write(&file, "FIRST ORIGINAL\n").unwrap();
    harness
        .wait_until(|h| {
            h.get_status_bar()
                .contains("changed on disk (buffer has unsaved")
        })
        .unwrap();
    for pass in ["reloaded once\n", "reloaded twice\n"] {
        std::fs::write(&other, pass).unwrap();
        harness
            .wait_until(|h| h.screen_to_string().contains(pass.trim_end()))
            .unwrap();
    }

    assert_eq!(fs.notes_digests.load(Ordering::SeqCst), 1);
    assert_eq!(fs.notes_reads.load(Ordering::SeqCst), 0);
}

/// Telling a drifted mtime from a change hashes the file where it lives
/// instead of reading it: on a remote filesystem a read is a download of
/// the whole file, on every change the poll notices. Once is enough — the
/// poll takes the new mtime, so later passes don't compare again.
#[test]
fn a_drifted_mtime_is_hashed_once_not_downloaded() {
    let (mut harness, dir, file, fs) = saved_then_skewed_clean();
    fs.notes_reads.store(0, Ordering::SeqCst);
    fs.notes_digests.store(0, Ordering::SeqCst);
    // A second file in a split of its own, whose reload shows when a poll
    // has run over both.
    let other = dir.path().join("other.txt");
    std::fs::write(&other, "other\n").unwrap();
    harness.open_file(&other).unwrap();
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Split Vertical").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    for pass in ["reloaded once\n", "reloaded twice\n"] {
        std::fs::write(&other, pass).unwrap();
        harness
            .wait_until(|h| h.screen_to_string().contains(pass.trim_end()))
            .unwrap();
    }

    assert_eq!(fs.notes_digests.load(Ordering::SeqCst), 1);
    assert_eq!(fs.notes_reads.load(Ordering::SeqCst), 0);
}
