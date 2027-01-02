//! Unified filesystem abstraction for platform-independent file and directory operations
//!
//! This module provides a single trait for all filesystem operations, allowing the editor
//! to work with different backends:
//! - `StdFileSystem`: Native filesystem using `std::fs`
//! - `VirtualFileSystem`: In-memory filesystem for WASM/browser (to be implemented)
//! - Custom implementations for remote agents, network filesystems, etc.
//!
//! The trait is synchronous. For async UI operations (like the file explorer),
//! callers should use `spawn_blocking` or similar patterns.

use std::io::{self, Read, Seek, Write};
use std::path::Path;
use std::time::SystemTime;

use crate::model::host_path::{AsHostPath, HostPath, HostPathBuf, PathStyle, Under};

// ============================================================================
// Directory Entry Types
// ============================================================================

/// Type of filesystem entry
#[cfg_attr(feature = "ts", derive(ts_rs::TS))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum EntryType {
    File,
    Directory,
    Symlink,
}

/// What a [`FileSystem::walk`] yields and how far it goes. Defaults match
/// project file search: files only, hidden entries skipped.
#[derive(Debug, Clone)]
pub struct WalkOptions<'a> {
    /// Directory basenames skipped at every depth.
    pub skip_dirs: &'a [&'a str],
    /// Include dot-prefixed entries. Off by default; a dotfile store needs it on.
    pub include_hidden: bool,
    /// Yield directories as well as files.
    pub include_dirs: bool,
    /// Maximum depth below `root`; depth 1 is a direct child.
    pub max_depth: usize,
    /// Stop after this many entries.
    pub max_entries: usize,
}

impl Default for WalkOptions<'_> {
    fn default() -> Self {
        Self {
            skip_dirs: &[],
            include_hidden: false,
            include_dirs: false,
            max_depth: usize::MAX,
            max_entries: 50_000,
        }
    }
}

/// The options [`FileSystem::walk_files`] walks with. Named so it is testable:
/// `walk_files` has no entry limit, and project search and grep rely on that.
pub(crate) fn walk_files_options<'a>(skip_dirs: &'a [&'a str]) -> WalkOptions<'a> {
    WalkOptions {
        skip_dirs,
        max_entries: usize::MAX,
        ..WalkOptions::default()
    }
}

/// One entry from a [`FileSystem::walk`].
#[derive(Debug, Clone)]
pub struct WalkEntry<'a> {
    /// Absolute path, in the walked filesystem's own spelling.
    pub path: &'a HostPath,
    /// Path relative to the walk root, with `/` between components on every
    /// platform. Only *between* components: a `\` inside a single file name
    /// is part of that name and is reported as-is, so consumers must split
    /// on `/` alone and never treat a `\` as a separator.
    pub rel: &'a str,
    pub entry_type: EntryType,
    /// Always carried: a walk has already stat'd every entry, and fetching it
    /// afterwards would cost a round trip per file on a remote.
    pub metadata: FileMetadata,
}

/// A directory entry returned by `read_dir`
#[cfg_attr(feature = "ts", derive(ts_rs::TS), ts(rename = "FsDirEntry"))]
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct DirEntry {
    /// Full path to the entry, in the listing filesystem's own spelling.
    pub path: HostPathBuf,
    /// File/directory name (last component of path)
    pub name: String,
    /// Type of entry
    pub entry_type: EntryType,
    /// Optional metadata (can be populated lazily)
    pub metadata: Option<FileMetadata>,
    /// For symlinks, whether the target is a directory
    pub symlink_target_is_dir: bool,
}

impl DirEntry {
    /// Create a new directory entry
    pub fn new(path: HostPathBuf, name: String, entry_type: EntryType) -> Self {
        Self {
            path,
            name,
            entry_type,
            metadata: None,
            symlink_target_is_dir: false,
        }
    }

    /// Create a symlink entry with target info
    pub fn new_symlink(path: HostPathBuf, name: String, target_is_dir: bool) -> Self {
        Self {
            path,
            name,
            entry_type: EntryType::Symlink,
            metadata: None,
            symlink_target_is_dir: target_is_dir,
        }
    }

    /// Add metadata to this entry
    pub fn with_metadata(mut self, metadata: FileMetadata) -> Self {
        self.metadata = Some(metadata);
        self
    }

    /// Returns true if this entry is a directory OR a symlink pointing to a directory
    pub fn is_dir(&self) -> bool {
        self.entry_type == EntryType::Directory
            || (self.entry_type == EntryType::Symlink && self.symlink_target_is_dir)
    }

    /// Returns true if this is a regular file (or symlink to file)
    pub fn is_file(&self) -> bool {
        self.entry_type == EntryType::File
            || (self.entry_type == EntryType::Symlink && !self.symlink_target_is_dir)
    }

    /// Returns true if this is a symlink
    pub fn is_symlink(&self) -> bool {
        self.entry_type == EntryType::Symlink
    }
}

// ============================================================================
// Metadata Types
// ============================================================================

/// Metadata about a file or directory
#[cfg_attr(feature = "ts", derive(ts_rs::TS))]
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct FileMetadata {
    /// Size in bytes (0 for directories)
    pub size: u64,
    /// Last modification time
    #[cfg_attr(
        feature = "ts",
        ts(type = "{ secs_since_epoch: number, nanos_since_epoch: number } | null")
    )]
    pub modified: Option<SystemTime>,
    /// File permissions (opaque, platform-specific)
    pub permissions: Option<FilePermissions>,
    /// Whether this is a hidden file (starts with . on Unix, hidden attribute on Windows)
    pub is_hidden: bool,
    /// Whether the file is read-only
    pub is_readonly: bool,
    /// File owner UID (Unix only)
    #[cfg(unix)]
    #[serde(default)]
    pub uid: Option<u32>,
    /// File owner GID (Unix only)
    #[cfg(unix)]
    #[serde(default)]
    pub gid: Option<u32>,
}

impl FileMetadata {
    /// Create minimal metadata with just size
    pub fn new(size: u64) -> Self {
        Self {
            size,
            modified: None,
            permissions: None,
            is_hidden: false,
            is_readonly: false,
            #[cfg(unix)]
            uid: None,
            #[cfg(unix)]
            gid: None,
        }
    }

    /// Builder: set modified time
    pub fn with_modified(mut self, modified: SystemTime) -> Self {
        self.modified = Some(modified);
        self
    }

    /// Builder: set hidden flag
    pub fn with_hidden(mut self, hidden: bool) -> Self {
        self.is_hidden = hidden;
        self
    }

    /// Builder: set readonly flag
    pub fn with_readonly(mut self, readonly: bool) -> Self {
        self.is_readonly = readonly;
        self
    }

    /// Builder: set permissions
    pub fn with_permissions(mut self, permissions: FilePermissions) -> Self {
        self.permissions = Some(permissions);
        self
    }
}

impl Default for FileMetadata {
    fn default() -> Self {
        Self::new(0)
    }
}

/// Opaque file permissions wrapper
#[cfg_attr(feature = "ts", derive(ts_rs::TS), ts(type = "number"))]
#[derive(Debug, Clone)]
pub struct FilePermissions {
    #[cfg(unix)]
    mode: u32,
    #[cfg(not(unix))]
    readonly: bool,
}

/// Permissions travel as Unix mode bits, whatever platform reads them: a
/// platform without them keeps what it can ([`FilePermissions::from_mode`]),
/// and sends its read-only flag as the bits that mean it.
impl serde::Serialize for FilePermissions {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        #[cfg(unix)]
        let mode = self.mode;
        #[cfg(not(unix))]
        let mode: u32 = if self.readonly { 0o444 } else { 0o644 };
        s.serialize_u32(mode)
    }
}

impl<'de> serde::Deserialize<'de> for FilePermissions {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        Ok(Self::from_mode(u32::deserialize(d)?))
    }
}

impl FilePermissions {
    /// Create from raw Unix mode bits
    #[cfg(unix)]
    pub fn from_mode(mode: u32) -> Self {
        Self { mode }
    }

    /// Create from raw mode (non-Unix: treated as readonly if no write bits)
    #[cfg(not(unix))]
    pub fn from_mode(mode: u32) -> Self {
        Self {
            readonly: mode & 0o222 == 0,
        }
    }

    /// Create from std::fs::Permissions
    #[cfg(unix)]
    pub fn from_std(perms: std::fs::Permissions) -> Self {
        use std::os::unix::fs::PermissionsExt;
        Self { mode: perms.mode() }
    }

    #[cfg(not(unix))]
    pub fn from_std(perms: std::fs::Permissions) -> Self {
        Self {
            readonly: perms.readonly(),
        }
    }

    /// Convert to std::fs::Permissions
    #[cfg(unix)]
    pub fn to_std(&self) -> std::fs::Permissions {
        use std::os::unix::fs::PermissionsExt;
        std::fs::Permissions::from_mode(self.mode)
    }

    #[cfg(not(unix))]
    pub fn to_std(&self) -> std::fs::Permissions {
        let mut perms = std::fs::Permissions::from(std::fs::metadata(".").unwrap().permissions());
        perms.set_readonly(self.readonly);
        perms
    }

    /// Get the Unix mode (if available)
    #[cfg(unix)]
    pub fn mode(&self) -> u32 {
        self.mode
    }

    /// Check if no write bits are set at all (any user).
    ///
    /// NOTE: On Unix, this only checks whether the mode has zero write bits.
    /// It does NOT check whether the *current user* can write. For that,
    /// use [`is_readonly_for_user`] with the appropriate uid/gid.
    pub fn is_readonly(&self) -> bool {
        #[cfg(unix)]
        {
            self.mode & 0o222 == 0
        }
        #[cfg(not(unix))]
        {
            self.readonly
        }
    }

    /// Check if the file is read-only for a specific user identified by
    /// `user_uid` and a set of group IDs the user belongs to.
    ///
    /// On non-Unix platforms, falls back to the simple readonly flag.
    #[cfg(unix)]
    pub fn is_readonly_for_user(
        &self,
        user_uid: u32,
        file_uid: u32,
        file_gid: u32,
        user_groups: &[u32],
    ) -> bool {
        // root can write to anything
        if user_uid == 0 {
            return false;
        }
        if user_uid == file_uid {
            return self.mode & 0o200 == 0;
        }
        if user_groups.contains(&file_gid) {
            return self.mode & 0o020 == 0;
        }
        self.mode & 0o002 == 0
    }
}

// ============================================================================
// File Handle Traits
// ============================================================================

/// A writable file handle
pub trait FileWriter: Write + Send {
    /// Sync all data to disk
    fn sync_all(&self) -> io::Result<()>;
}

// ============================================================================
// Patch Operations for Efficient Remote Saves
// ============================================================================

/// An operation in a patched write - either copy from source or insert new data
#[derive(Debug, Clone)]
pub enum WriteOp<'a> {
    /// Copy bytes from the source file at the given offset
    Copy { offset: u64, len: u64 },
    /// Insert new data
    Insert { data: &'a [u8] },
}

/// Wrapper around std::fs::File that implements FileWriter
struct StdFileWriter(std::fs::File);

impl Write for StdFileWriter {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.0.write(buf)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.0.flush()
    }
}

impl FileWriter for StdFileWriter {
    fn sync_all(&self) -> io::Result<()> {
        self.0.sync_all()
    }
}

/// A readable and seekable file handle
pub trait FileReader: Read + Seek + Send {}

/// Wrapper around std::fs::File that implements FileReader
struct StdFileReader(std::fs::File);

impl Read for StdFileReader {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        self.0.read(buf)
    }
}

impl Seek for StdFileReader {
    fn seek(&mut self, pos: io::SeekFrom) -> io::Result<u64> {
        self.0.seek(pos)
    }
}

impl FileReader for StdFileReader {}

// ============================================================================
// File Search Types
// ============================================================================
//
// Used by `FileSystem::search_file` for project-wide search.  The search
// runs where the data lives: `StdFileSystem` scans locally, `RemoteFileSystem`
// delegates to the remote agent so only matches cross the network.
//
// The local search loads the file into a `TextBuffer` and searches it with
// `RegexSearch`, the search every open buffer is searched with too (Ctrl+F,
// replace, and open buffers in project search), so both give the same
// matches and the same `SearchMatch`.

/// Options for searching within a file via `FileSystem::search_file`.
#[cfg_attr(feature = "ts", derive(ts_rs::TS))]
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub struct FileSearchOptions {
    /// If true, treat pattern as a literal string (regex-escape it).
    pub fixed_string: bool,
    /// If true, match case-sensitively.
    pub case_sensitive: bool,
    /// If true, match whole words only (wrap with `\b`).
    pub whole_word: bool,
    /// Maximum number of matches to return.
    pub max_matches: usize,
}

/// A single search match with position and context.
pub use crate::model::buffer::SearchMatch;

/// A file's size and the SHA-256 of its bytes: enough to tell whether it
/// still holds bytes seen earlier, without keeping them. SHA-256 so the
/// answer is the same on any host and in any release — a remote agent
/// computes it where the file lives ([`FileSystem::content_digest`]).
#[cfg_attr(feature = "ts", derive(ts_rs::TS))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct ContentDigest {
    pub size: u64,
    #[cfg_attr(feature = "ts", ts(type = "number[]"))]
    pub sha256: [u8; 32],
}

impl ContentDigest {
    /// The digest of `chunks` written one after another: equal to the
    /// digest of their concatenation.
    pub fn of_chunks<'a>(chunks: impl IntoIterator<Item = &'a [u8]>) -> Self {
        use sha2::{Digest, Sha256};
        let mut hasher = Sha256::new();
        let mut size = 0u64;
        for chunk in chunks {
            hasher.update(chunk);
            size += chunk.len() as u64;
        }
        Self {
            size,
            sha256: hasher.finalize().into(),
        }
    }

    /// The digest of `bytes`.
    pub fn of(bytes: &[u8]) -> Self {
        Self::of_chunks([bytes])
    }

    /// The digest of everything `reader` yields, read a chunk at a time.
    pub fn of_reader(mut reader: impl Read) -> io::Result<Self> {
        use sha2::{Digest, Sha256};
        let mut hasher = Sha256::new();
        let mut size = 0u64;
        let mut chunk = vec![0u8; CONTENT_DIGEST_CHUNK];
        loop {
            let n = match reader.read(&mut chunk) {
                Ok(0) => break,
                Ok(n) => n,
                Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e),
            };
            hasher.update(&chunk[..n]);
            size += n as u64;
        }
        Ok(Self {
            size,
            sha256: hasher.finalize().into(),
        })
    }
}

/// How much of a file [`ContentDigest::of_reader`] holds at once.
const CONTENT_DIGEST_CHUNK: usize = 64 * 1024;

// ============================================================================
// FileSystem Trait
// ============================================================================

/// Unified trait for all filesystem operations
///
/// This trait provides both file content I/O and directory operations.
/// Implementations can be:
/// - `StdFileSystem`: Native filesystem using `std::fs`
/// - `VirtualFileSystem`: In-memory for WASM/browser
/// - Custom backends for remote agents, network filesystems, etc.
///
/// All methods are synchronous. For async UI operations, use `spawn_blocking`.
pub trait FileSystem: Send + Sync {
    /// Which platform's rules this filesystem's paths follow.
    ///
    /// The filesystem is the authority on this: a local one knows it at
    /// compile time, and the SSH agent runs on the host and reports `os.sep`.
    /// Required rather than defaulted on purpose — a default would be a guess
    /// wearing a trait method's clothes, and guessing is what
    /// sinelaw/fresh#3762 is about removing.
    fn style(&self) -> PathStyle;

    /// Read `path` under this filesystem's rules.
    ///
    /// The usual way to operate on a path: `fs.at(p).parent()` rather than
    /// guessing the style from how `p` is spelled.
    fn at<'a>(&self, path: &'a HostPath) -> Under<'a> {
        path.under(self.style())
    }

    // ========================================================================
    // File Content Operations
    // ========================================================================

    /// Read entire file into memory
    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>>;

    /// Read a range of bytes from a file (for lazy loading large files)
    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>>;

    /// Count `\n` bytes in a file range without returning the data.
    ///
    /// Used by the line-feed scanner to count newlines in unloaded chunks.
    /// Remote filesystem implementations can override this to count on the
    /// server side, avoiding the transfer of chunk bytes over the network.
    ///
    /// The default implementation reads the range and counts locally.
    fn count_line_feeds_in_range(
        &self,
        path: &HostPath,
        offset: u64,
        len: usize,
    ) -> io::Result<usize> {
        let data = self.read_range(path, offset, len)?;
        Ok(data.iter().filter(|&&b| b == b'\n').count())
    }

    /// The size and SHA-256 of the file at `path`.
    ///
    /// Used to tell whether a file still holds what the editor saved there
    /// (issue #3380). Remote filesystem implementations override this to
    /// hash on the server side, so only the digest crosses the network.
    ///
    /// The default implementation streams the file through
    /// [`FileSystem::open_file`] a chunk at a time, never holding all of it.
    fn content_digest(&self, path: &HostPath) -> io::Result<ContentDigest> {
        ContentDigest::of_reader(self.open_file(path)?)
    }

    /// Write data to file atomically (temp file + rename).
    ///
    /// The original's permissions are carried over, and — where the backend
    /// can — its owner, group and extended attributes. When those can't be
    /// kept, or the file has other hard links, the file is still replaced:
    /// right for the editor's own files (config, workspace, recovery data).
    /// Saving a user's file goes through
    /// [`FileSystem::replace_file_preserving_identity`] instead.
    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()>;

    /// Replace `path` with `data` atomically (temp file + rename), but only
    /// if the new file can stand in for the old one: the same owner, group,
    /// permissions and extended attributes, and no other hard links left
    /// pointing at the old content. Otherwise returns
    /// [`ReplaceError::IdentityNotPreserved`] without having changed `path`,
    /// so the caller can overwrite it in place instead.
    ///
    /// The default is [`FileSystem::write_file`], for backends that keep a
    /// file's identity themselves or can't tell (remote hosts, test
    /// filesystems); wrappers forward it to what they wrap.
    fn replace_file_preserving_identity(
        &self,
        path: &HostPath,
        data: &[u8],
    ) -> Result<(), ReplaceError> {
        self.write_file(path, data).map_err(ReplaceError::Io)
    }

    /// Create a file for writing, returns a writer handle
    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>>;

    /// Open a file for reading, returns a reader handle
    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>>;

    /// Open a file for writing in-place (truncating, preserves ownership on Unix)
    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>>;

    /// Open a file for appending (creates if doesn't exist)
    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>>;

    /// Set file length (truncate or extend with zeros)
    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()>;

    /// Write a file using a patch recipe (optimized for remote filesystems).
    ///
    /// This allows saving edited files by specifying which parts to copy from
    /// the original and which parts are new content. For remote filesystems,
    /// this avoids transferring unchanged portions over the network.
    ///
    /// # Arguments
    /// * `src_path` - The original file to read from (for Copy operations)
    /// * `dst_path` - The destination file (often same as src_path)
    /// * `ops` - The sequence of operations to build the new file
    ///
    /// The default implementation flattens all operations into memory and
    /// calls `write_file`. Remote implementations can override this to send
    /// the recipe and let the remote host do the reconstruction.
    fn write_patched(
        &self,
        src_path: &HostPath,
        dst_path: &HostPath,
        ops: &[WriteOp],
    ) -> io::Result<()> {
        // Default implementation: flatten to buffer and write
        let mut buffer = Vec::new();
        for op in ops {
            match op {
                WriteOp::Copy { offset, len } => {
                    let data = self.read_range(src_path, *offset, *len as usize)?;
                    buffer.extend_from_slice(&data);
                }
                WriteOp::Insert { data } => {
                    buffer.extend_from_slice(data);
                }
            }
        }
        self.write_file(dst_path, &buffer)
    }

    // ========================================================================
    // File Operations
    // ========================================================================

    /// Rename/move a file or directory atomically
    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()>;

    /// Copy a file (fallback when rename fails across filesystems)
    fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64>;

    /// Remove a file
    fn remove_file(&self, path: &HostPath) -> io::Result<()>;

    /// Remove an empty directory
    fn remove_dir(&self, path: &HostPath) -> io::Result<()>;

    // There is deliberately no `remove_dir_all` here.
    //
    // The one that was here walked the tree itself, and `DirEntry::is_dir()`
    // answers true for a symlink *pointing at* a directory — so it descended
    // through links and deleted the contents of whatever they pointed at,
    // anywhere on the disk, then failed with `ENOTDIR` on the link, reporting
    // an error only once the data was gone. Guarding the entries it walked
    // still left the case where the path it was handed was itself a link.
    //
    // Nothing in the editor needs to walk a tree to delete it. The file
    // explorer — the only caller that ever did — moves the entry to the
    // system trash in one operation instead, which cannot follow a link and
    // which the user can undo. See `App::trash_path`.

    /// Recursively copy a directory and all its contents to dst.
    ///
    /// This follows symlinks: a link to a directory is copied as the
    /// directory it names. That duplicates data rather than destroying any,
    /// and there is no symlink-creating operation on this trait to do better
    /// with. A symlink that points at one of its own ancestors will recurse
    /// until the disk fills.
    fn copy_dir_all(&self, src: &HostPath, dst: &HostPath) -> io::Result<()> {
        self.create_dir_all(dst)?;
        for entry in self.read_dir(src)? {
            let dst_child = self.at(dst).join_name(std::ffi::OsStr::new(&entry.name));
            if entry.is_dir() {
                self.copy_dir_all(&entry.path, &dst_child)?;
            } else {
                self.copy(&entry.path, &dst_child)?;
            }
        }
        Ok(())
    }

    // ========================================================================
    // Metadata Operations
    // ========================================================================

    /// Get file/directory metadata
    fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata>;

    /// Get symlink metadata (doesn't follow symlinks)
    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata>;

    /// Check if path exists
    fn exists(&self, path: &HostPath) -> bool {
        self.metadata(path).is_ok()
    }

    /// Check if path exists, returns metadata if it does
    fn metadata_if_exists(&self, path: &HostPath) -> Option<FileMetadata> {
        self.metadata(path).ok()
    }

    /// Check if path is a directory
    fn is_dir(&self, path: &HostPath) -> io::Result<bool>;

    /// Check if path is a file
    fn is_file(&self, path: &HostPath) -> io::Result<bool>;

    /// Check if the current user has write permission to the given path.
    ///
    /// On Unix, this considers file ownership, group membership (including
    /// supplementary groups), and the relevant permission bits. On other
    /// platforms it falls back to the standard readonly check.
    ///
    /// Returns `false` if the path doesn't exist or metadata can't be read.
    fn is_writable(&self, path: &HostPath) -> bool {
        self.metadata(path).map(|m| !m.is_readonly).unwrap_or(false)
    }

    /// Set file permissions
    fn set_permissions(&self, path: &HostPath, permissions: &FilePermissions) -> io::Result<()>;

    // ========================================================================
    // Directory Operations
    // ========================================================================

    /// List entries in a directory (non-recursive)
    fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>>;

    /// Create a directory
    fn create_dir(&self, path: &HostPath) -> io::Result<()>;

    /// Create a directory and all parent directories
    fn create_dir_all(&self, path: &HostPath) -> io::Result<()>;

    // ========================================================================
    // Path Operations
    // ========================================================================

    /// Get canonical (absolute, normalized) path
    fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf>;

    // ========================================================================
    // Utility Methods
    // ========================================================================

    /// Get the current user's UID (Unix only, returns 0 on other platforms)
    fn current_uid(&self) -> u32;

    /// Check if the current user is the owner of the file
    fn is_owner(&self, path: &HostPath) -> bool {
        #[cfg(unix)]
        {
            if let Ok(meta) = self.metadata(path) {
                if let Some(uid) = meta.uid {
                    return uid == self.current_uid();
                }
            }
            true
        }
        #[cfg(not(unix))]
        {
            let _ = path;
            true
        }
    }

    /// Get a temporary file path next to `path` for atomic writes.
    ///
    /// Each call returns a fresh name (see [`sibling_temp_path`]); open it with
    /// [`FileSystem::create_new_file`] so an existing file is never clobbered.
    fn temp_path_for(&self, path: &HostPath) -> HostPathBuf {
        sibling_temp_path(self.at(path))
    }

    /// Create a file that must not exist yet, atomically: fails with
    /// `AlreadyExists` if it does, and never opens a file someone else
    /// created in between (`O_EXCL` locally). No default — a check followed
    /// by a create would race; a backend that can't do it atomically returns
    /// `Unsupported`.
    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>>;

    /// Like [`FileSystem::create_new_file`], but readable and writable only
    /// by its owner (0600 on unix) from the moment it exists — for a copy of
    /// some file's content kept away from that file, where its permissions
    /// no longer guard it. No default — creating the file and narrowing its
    /// permissions afterwards leaves a window in which anyone may open it; a
    /// backend that can't create it that way returns `Unsupported`.
    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>>;

    /// Get a unique temporary file path (using timestamp and PID)
    fn unique_temp_path(&self, dest_path: &HostPath) -> HostPathBuf {
        let temp_dir = std::env::temp_dir();
        let timestamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        temp_dir
            .as_host()
            .under(PathStyle::host())
            .join_name(std::ffi::OsStr::new(&format!(
                "{}-{}-{}.tmp",
                temp_name_stem(self.at(dest_path)),
                std::process::id(),
                timestamp
            )))
    }

    // ========================================================================
    // Remote Connection Info
    // ========================================================================

    /// Get remote connection info if this is a remote filesystem
    ///
    /// Returns `Some("user@host")` for remote filesystems, `None` for local.
    /// Used to display remote connection status in the UI.
    fn remote_connection_info(&self) -> Option<&str> {
        None
    }

    /// The machine this filesystem's folders are on, as far as keeping a
    /// folder's decisions apart goes (its Workspace Trust): `None` for this
    /// machine's own folders, else the host's name (`[user@]host[:port]` for
    /// SSH). `/home/me/proj` there and `/home/me/proj` here are different
    /// folders, so trusting one must not trust the other.
    fn trust_place(&self) -> Option<&str> {
        self.remote_connection_info()
    }

    /// Check if a remote filesystem is currently connected.
    ///
    /// Returns `true` for local filesystems (always "connected") and for
    /// remote filesystems with a healthy connection. Returns `false` when
    /// the remote connection has been lost (e.g., timeout, SSH disconnect).
    fn is_remote_connected(&self) -> bool {
        true
    }

    /// Stable id of the remote agent channel backing this filesystem, if any.
    /// `None` for local filesystems. Lets the editor map a reconnect
    /// notification back to the owning window. See `AgentChannel::id`.
    fn remote_channel_id(&self) -> Option<u64> {
        None
    }

    /// A handle notified once per successful transport hot-swap of the backing
    /// agent channel. `None` for local filesystems. The editor awaits this to
    /// drive event-driven reconnect handling (respawning embedded terminals)
    /// instead of polling `is_remote_connected()`.
    fn remote_reconnect_notify(&self) -> Option<std::sync::Arc<tokio::sync::Notify>> {
        None
    }

    /// The user asks for a lost remote connection now, rather than at its
    /// own next attempt. Its failure is [`Self::take_remote_retry_failure`].
    fn retry_remote_connection(&self) {}

    /// Why the attempt [`Self::retry_remote_connection`] asked for failed,
    /// once.
    fn take_remote_retry_failure(&self) -> Option<String> {
        None
    }

    /// Get the home directory for this filesystem
    ///
    /// For local filesystems, returns the local home directory.
    /// For remote filesystems, returns the remote home directory.
    fn home_dir(&self) -> io::Result<HostPathBuf> {
        dirs::home_dir()
            .map(HostPathBuf::from_path_buf)
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "home directory not found"))
    }

    /// `input` with a leading `~` replaced by *this* filesystem's home
    /// directory.
    ///
    /// The home comes from [`FileSystem::home_dir`] and the join from this
    /// filesystem's style, so `~/notes.txt` typed against a remote workspace
    /// names a file on the *host*. Asking `dirs::home_dir()` instead — as the
    /// editor used to — answered for whatever machine the editor runs on,
    /// which is the wrong machine and the same bug as #3758.
    ///
    /// Only a bare `~`, or a `~` followed by a separator, is expanded.
    /// `~bob` is another user's home: this filesystem has not been asked
    /// where that is, so the text is left alone rather than turned into
    /// `<home>/bob`, which is a different directory entirely.
    ///
    /// The input unchanged when there is no `~` to expand, or when the home
    /// directory cannot be determined.
    fn expand_tilde(&self, input: &str) -> HostPathBuf {
        expand_tilde_under(self.style(), self.home_dir().ok().as_deref(), input)
    }

    /// `typed` — a path a person typed or a program printed — resolved
    /// against `base` under this filesystem's rules: `~` expanded by
    /// [`FileSystem::expand_tilde`], an already-rooted path kept as it is,
    /// and anything else joined onto `base`.
    ///
    /// Both halves used to be the client's. `Path::is_absolute` wants a drive
    /// letter on Windows, so a remote `/home/user/proj` was taken for
    /// relative; and `Path::join` appends the client's separator, so joining
    /// `src/x.rs` onto that base produced `/home/user/proj\src/x.rs` — one
    /// file name the host does not have.
    fn resolve_typed_path(&self, base: &HostPath, typed: &str) -> HostPathBuf {
        let expanded = self.expand_tilde(typed);
        if self.at(&expanded).is_absolute() {
            return expanded;
        }
        self.at(base).join_rel(&expanded.to_wire_string())
    }

    // ========================================================================
    // Search Operations
    // ========================================================================

    /// Search a file on disk for a pattern, returning its matches (up to
    /// `opts.max_matches`) — the whole file in one call.
    ///
    /// The search runs where the data lives: `StdFileSystem` reads and
    /// scans locally; `RemoteFileSystem` sends a stateless RPC to the
    /// remote agent.  Only matches cross the network.
    ///
    /// An open buffer is searched as it is, with `RegexSearch`, which sees
    /// its unsaved edits.
    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &FileSearchOptions,
    ) -> io::Result<Vec<SearchMatch>>;

    /// Write file using sudo (for root-owned files).
    ///
    /// This writes the file with elevated privileges, preserving the specified
    /// permissions and ownership. Used when normal write fails due to permissions.
    ///
    /// - `path`: Destination file path
    /// - `data`: File contents to write
    /// - `mode`: File permissions to set (e.g., 0o644), or `None` to leave them
    ///   as the write left them (an existing file keeps its own, a new one
    ///   gets root's umask)
    /// - `owner`: `(uid, gid)` to set, or `None` to leave ownership alone
    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()>;

    // ========================================================================
    // Directory Walking
    // ========================================================================

    /// Recursively walk a directory tree, invoking `on_entry` for each entry `opts` selects.
    ///
    /// Skips `opts.skip_dirs` basenames and, unless `opts.include_hidden`,
    /// dot-prefixed entries.  The walk stops early when:
    /// - `on_entry` returns `false` (caller reached its limit),
    /// - `opts.max_entries` entries have been reported, or
    /// - `cancel` is set to `true` (e.g. user closed the dialog).
    ///
    /// An unreadable directory, the root included, is skipped; a missing root
    /// is an empty walk, not an error.
    ///
    /// `skip_dirs` entries are **basenames** matched at every depth
    /// (e.g. `"node_modules"` skips every `node_modules` directory in the
    /// tree).
    ///
    /// // TODO: support .gitignore-style glob patterns in addition to
    /// // basename matching, so callers can express richer ignore rules
    /// // (e.g. `build/`, `*.o`, `vendor/**`).
    ///
    /// Each implementation must walk the filesystem it owns.  Local
    /// implementations should iterate `std::fs::read_dir` lazily (not
    /// collect into a Vec) so memory stays O(tree depth).  Remote
    /// implementations should walk server-side and stream results back
    /// via the channel, avoiding per-directory round-trips.
    fn walk(
        &self,
        root: &HostPath,
        opts: &WalkOptions<'_>,
        cancel: &std::sync::atomic::AtomicBool,
        on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
    ) -> io::Result<()>;

    /// Every ancestor of `start` (and `start` itself) that directly contains
    /// one of `markers`, nearest first.
    ///
    /// This is the "climb until you find the project root" question that
    /// several features ask: the nearest `compile_commands.json` for a `.h`
    /// header, an LSP server's root markers, and so on. Callers that want
    /// only the closest match take `.first()`; callers that must inspect the
    /// contents of each candidate — where an outer directory can still be the
    /// answer if the nearest one does not qualify — iterate.
    ///
    /// A marker is matched by *existence*, not by kind, so directory markers
    /// such as `.git` count.
    ///
    /// `max_dirs` bounds how many directories are examined, counting `start`
    /// itself; `None` climbs to the filesystem root. Missing or unreadable
    /// directories are skipped rather than reported as errors, so the result
    /// is "what we could see", and an empty vector means "no marker found".
    ///
    /// The default implementation walks the ancestors itself, which is right
    /// for any filesystem whose metadata calls are cheap. **A remote
    /// implementation should override it with a single server-side request**:
    /// the default costs one round trip per directory per marker, and this
    /// runs on latency-sensitive paths like opening a file. This is the same
    /// reasoning that puts the tree walk behind [`Self::walk`] rather than
    /// leaving callers to recurse with `read_dir`.
    fn find_up(
        &self,
        start: &HostPath,
        markers: &[&str],
        max_dirs: Option<usize>,
    ) -> io::Result<Vec<HostPathBuf>> {
        let mut found = Vec::new();
        let mut current = Some(start);
        let mut visited = 0usize;
        while let Some(dir) = current {
            if max_dirs.is_some_and(|max| visited >= max) {
                break;
            }
            if markers.iter().any(|m| {
                self.exists(
                    self.at(dir)
                        .join_name(std::ffi::OsStr::new(m))
                        .as_host_path(),
                )
            }) {
                found.push(dir.to_host_path_buf());
            }
            visited += 1;
            current = self.at(dir).parent();
        }
        Ok(found)
    }

    /// Walk `root`, reporting every non-hidden file. A provided method over
    /// [`Self::walk`], so a filesystem implements one method, not two.
    fn walk_files(
        &self,
        root: &HostPath,
        skip_dirs: &[&str],
        cancel: &std::sync::atomic::AtomicBool,
        on_file: &mut dyn FnMut(&HostPath, &str) -> bool,
    ) -> io::Result<()> {
        let opts = walk_files_options(skip_dirs);
        self.walk(root, &opts, cancel, &mut |entry| {
            if entry.entry_type == EntryType::File {
                on_file(entry.path, entry.rel)
            } else {
                true
            }
        })
    }
}

// ============================================================================
// FileSystemExt - Async Extension Trait
// ============================================================================

/// Async extension trait for FileSystem
///
/// This trait provides async versions of FileSystem methods using native
/// Rust async fn (no async_trait crate needed). Default implementations
/// simply call the sync methods, which works for local filesystem operations.
///
/// For truly async backends (network FS, remote agents), implementations
/// can override these methods with actual async implementations.
///
/// Note: This trait is NOT object-safe due to async fn. Use generics
/// (`impl FileSystem` or `F: FileSystem`) instead of `dyn FileSystem`
/// when async methods are needed.
///
/// # Example
///
/// ```ignore
/// async fn list_files<F: FileSystem>(fs: &F, path: &Path) -> io::Result<Vec<DirEntry>> {
///     fs.read_dir_async(path).await
/// }
/// ```
pub trait FileSystemExt: FileSystem {
    /// Async version of read_file
    fn read_file_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<Vec<u8>>> + Send {
        async { self.read_file(path) }
    }

    /// Async version of read_range
    fn read_range_async(
        &self,
        path: &HostPath,
        offset: u64,
        len: usize,
    ) -> impl std::future::Future<Output = io::Result<Vec<u8>>> + Send {
        async move { self.read_range(path, offset, len) }
    }

    /// Async version of count_line_feeds_in_range
    fn count_line_feeds_in_range_async(
        &self,
        path: &HostPath,
        offset: u64,
        len: usize,
    ) -> impl std::future::Future<Output = io::Result<usize>> + Send {
        async move { self.count_line_feeds_in_range(path, offset, len) }
    }

    /// Async version of write_file
    fn write_file_async(
        &self,
        path: &HostPath,
        data: &[u8],
    ) -> impl std::future::Future<Output = io::Result<()>> + Send {
        async { self.write_file(path, data) }
    }

    /// Async version of metadata
    fn metadata_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<FileMetadata>> + Send {
        async { self.metadata(path) }
    }

    /// Async version of exists
    fn exists_async(&self, path: &HostPath) -> impl std::future::Future<Output = bool> + Send {
        async { self.exists(path) }
    }

    /// Async version of is_dir
    fn is_dir_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<bool>> + Send {
        async { self.is_dir(path) }
    }

    /// Async version of is_file
    fn is_file_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<bool>> + Send {
        async { self.is_file(path) }
    }

    /// Async version of read_dir
    fn read_dir_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<Vec<DirEntry>>> + Send {
        async { self.read_dir(path) }
    }

    /// Async version of canonicalize
    fn canonicalize_async(
        &self,
        path: &HostPath,
    ) -> impl std::future::Future<Output = io::Result<HostPathBuf>> + Send {
        async { self.canonicalize(path) }
    }
}

/// `path` on this machine with its links resolved and its name made whole
/// (`std::fs::canonicalize`), as paths are written: on Windows without the
/// `\\?\` prefix `std` gives it, which no URI, user or other program
/// spells, unless the path needs it (too long for the plain form, or a
/// name the plain form reads as something else).
pub fn canonical_path(path: impl AsRef<Path>) -> io::Result<std::path::PathBuf> {
    let canonical = std::fs::canonicalize(path)?;
    Ok(crate::primitives::path_utils::strip_verbatim_prefix(&canonical).into_owned())
}

/// [`canonical_path`] as a method of a path: the one canonical form of a
/// path on this machine, in place of `Path::canonicalize`.
pub trait Canonical {
    fn canonical(&self) -> io::Result<std::path::PathBuf>;
}

impl Canonical for Path {
    fn canonical(&self) -> io::Result<std::path::PathBuf> {
        canonical_path(self)
    }
}

/// Blanket implementation: all FileSystem types automatically get async methods
impl<T: FileSystem> FileSystemExt for T {}

/// Why replacing a file with a new one (write-then-rename) would not leave
/// the same file behind.
#[derive(Debug)]
pub enum IdentityLoss {
    /// The file has other hard links, which would keep the old content.
    HardLinks,
    /// The new file can't be given the original's owner/group or one of its
    /// extended attributes (e.g. a group the user isn't a member of).
    Attributes(io::Error),
}

impl std::fmt::Display for IdentityLoss {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::HardLinks => write!(f, "the file has other hard links"),
            Self::Attributes(e) => write!(f, "can't carry owner/xattrs over to a new file ({e})"),
        }
    }
}

/// Error from [`FileSystem::replace_file_preserving_identity`].
#[derive(Debug)]
pub enum ReplaceError {
    /// The file was left untouched: a replacement wouldn't be the same file.
    IdentityNotPreserved(IdentityLoss),
    /// The write itself failed.
    Io(io::Error),
}

impl From<io::Error> for ReplaceError {
    fn from(e: io::Error) -> Self {
        Self::Io(e)
    }
}

impl std::fmt::Display for ReplaceError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::IdentityNotPreserved(loss) => {
                write!(f, "replacing the file would not preserve it: {loss}")
            }
            Self::Io(e) => e.fmt(f),
        }
    }
}

impl std::error::Error for ReplaceError {}

/// Create a new, uniquely named temp file next to `path`, readable only by
/// its owner (see [`FileSystem::create_new_private_file`]), to hold content
/// meant for `path` until it can be written there. Never opens a file that
/// already exists.
pub fn create_private_temp_file_for(
    fs: &dyn FileSystem,
    path: &HostPath,
) -> io::Result<(HostPathBuf, Box<dyn FileWriter>)> {
    retry_on_name_clash(|| {
        let temp_path = fs.temp_path_for(path);
        let file = fs.create_new_private_file(&temp_path)?;
        Ok((temp_path, file))
    })
}

/// `std::fs::rename`, waiting a moment, on Windows, for a file in the way
/// to be let go.
///
/// Windows refuses to move a file (or a folder with one in it) that another
/// process holds open without leaving it deletable: an antivirus scan of a
/// file just written, an indexer, a program reading it. Such a hold is
/// brief, and the move done a moment later succeeds, so a rename that fails
/// with `ERROR_SHARING_VIOLATION`, and only that, is tried again for a
/// couple of seconds (as Git for Windows does for the same reason). Any
/// other error, or one that outlasts that, is the caller's. Elsewhere a
/// file held open can be moved, and this is `std::fs::rename`.
pub(crate) fn rename_when_free(from: &Path, to: &Path) -> io::Result<()> {
    rename_when_free_within(from, to, std::time::Duration::from_secs(2))
}

/// [`rename_when_free`], giving the file in the way `patience` to be let go.
#[cfg_attr(not(windows), allow(unused_variables))]
fn rename_when_free_within(
    from: &Path,
    to: &Path,
    patience: std::time::Duration,
) -> io::Result<()> {
    #[cfg(windows)]
    {
        const ERROR_SHARING_VIOLATION: i32 = 32;
        let give_up = std::time::Instant::now() + patience;
        let mut wait = std::time::Duration::from_millis(10);
        loop {
            match std::fs::rename(from, to) {
                Err(e)
                    if e.raw_os_error() == Some(ERROR_SHARING_VIOLATION)
                        && std::time::Instant::now() < give_up =>
                {
                    std::thread::sleep(wait);
                    wait = (wait * 2).min(std::time::Duration::from_millis(200));
                }
                done => return done,
            }
        }
    }
    #[cfg(not(windows))]
    {
        std::fs::rename(from, to)
    }
}

/// Run `create`, which creates a file under a freshly picked temp name, again
/// while the name it picked turns out to exist already.
fn retry_on_name_clash<T>(mut create: impl FnMut() -> io::Result<T>) -> io::Result<T> {
    const ATTEMPTS: usize = 16;
    let mut attempt = 0;
    loop {
        match create() {
            Err(e) if e.kind() == io::ErrorKind::AlreadyExists && attempt + 1 < ATTEMPTS => {
                attempt += 1;
            }
            result => return result,
        }
    }
}

/// The body of [`FileSystem::expand_tilde`], with the two things it needs
/// passed in: `style`, the rules the path reads under, and `home`, the home
/// directory of the filesystem doing the expanding (`None` when it has none
/// to offer).
///
/// Free-standing so it can be tested for a *remote* home under *either*
/// platform's rules. As a method it could only ever have been tested against
/// whichever machine the suite happened to run on — which is the same
/// confusion the function existed to remove.
pub fn expand_tilde_under(style: PathStyle, home: Option<&HostPath>, input: &str) -> HostPathBuf {
    let literal = || HostPathBuf::from_path_buf(std::path::PathBuf::from(input));
    let Some(rest) = input.strip_prefix('~') else {
        return literal();
    };
    let is_separator = |c: char| c.is_ascii() && style.is_separator(c as u8);
    // `~bob` is some other user's home, which this filesystem has not been
    // asked for. Only `~` and `~<separator>` name *this* home.
    let names_this_home = match rest.chars().next() {
        None => true,
        Some(c) => is_separator(c),
    };
    if !names_this_home {
        return literal();
    }
    let Some(home) = home else {
        return literal();
    };
    let rest = rest.trim_start_matches(is_separator);
    if rest.is_empty() {
        return home.to_host_path_buf();
    }
    home.under(style).join_rel(rest)
}

/// A temp-file path in the same directory as `path`, for write-then-rename.
///
/// The name is `.<file name>.<pid>.<n>.tmp`, where `n` is a per-process
/// counter and a long file name is cut short (see [`temp_name_stem`]), so it never coincides with a real sibling such as `foo.tmp`
/// (issue #3377) and two saves never share a temp file. Callers still open it
/// with `create_new` semantics, since a stale file from an earlier process
/// with the same pid may exist.
pub fn sibling_temp_path(path: Under<'_>) -> HostPathBuf {
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);

    let n = COUNTER.fetch_add(1, Ordering::Relaxed);
    let mut out = path.path().to_host_path_buf();
    out.set_file_name_in(
        path.style(),
        std::ffi::OsStr::new(&format!(
            ".{}.{}.{n}.tmp",
            temp_name_stem(path),
            std::process::id()
        )),
    );
    out
}

/// The longest file name a temp name built from another file's name may
/// have. Some filesystems allow far fewer bytes than the usual 255 — eCryptfs
/// about 143, after its encrypted-name overhead — and a file whose own name
/// fits there must still be saveable (issue #3409).
pub const MAX_TEMP_NAME_BYTES: usize = 143;

/// See [`temp_name_stem`]: the prefixes, pids, counters and timestamps of
/// the temp names built on it take at most ~75 bytes more.
pub const TEMP_NAME_STEM_BYTES: usize = 64;

/// The part of `path`'s file name a temp name made for it carries: the whole
/// name when short, else its first [`TEMP_NAME_STEM_BYTES`] bytes (on a char
/// boundary). It only helps a person tell whose temp file it is; the pid and
/// counter around it are what make the name unique. Short enough that every
/// temp name built on it stays within [`MAX_TEMP_NAME_BYTES`].
pub fn temp_name_stem(path: Under<'_>) -> String {
    let file_name = path
        .file_name()
        .map(|n| n.to_string_lossy())
        .unwrap_or_else(|| "fresh-save".into());
    let mut end = file_name.len().min(TEMP_NAME_STEM_BYTES);
    while !file_name.is_char_boundary(end) {
        end -= 1;
    }
    file_name[..end].to_string()
}

/// The pid in a name [`sibling_temp_path`] makes (`.<name>.<pid>.<n>.tmp`),
/// or `None` for any other file name. Lets a sweep of a directory tell a temp
/// file left by a process that died mid-write from one being written now.
pub fn sibling_temp_pid(file_name: &str) -> Option<u32> {
    let rest = file_name.strip_prefix('.')?.strip_suffix(".tmp")?;
    let mut parts = rest.rsplitn(3, '.');
    parts.next()?.parse::<u64>().ok()?;
    let pid = parts.next()?.parse().ok()?;
    parts.next().filter(|name| !name.is_empty())?;
    Some(pid)
}

// ============================================================================
// Default search_file implementation
// ============================================================================

impl FileSearchOptions {
    /// `pattern` compiled for searching with these options.
    pub fn query(&self, pattern: &str) -> io::Result<crate::model::buffer::SearchQuery> {
        crate::model::buffer::SearchQuery::new(
            pattern,
            !self.fixed_string,
            self.whole_word,
            self.case_sensitive,
        )
        .map_err(|e| io::Error::new(io::ErrorKind::InvalidInput, e))
    }
}

/// Maximum per-file size for unbounded project-wide search.  Files larger
/// than this are treated as binary and skipped: searching multi-gigabyte
/// archives, model weights, or audio files would otherwise lock up the
/// editor for minutes (issue #1342).  Source files virtually never exceed
/// this limit; users wanting to search huge text logs should open them
/// and search the open buffer.
pub const MAX_PROJECT_SEARCH_FILE_SIZE: u64 = 10 * 1024 * 1024;

/// Filename extensions that always represent binary content for project
/// search.  Files matching this list are skipped before any I/O — no
/// `stat`, no header read — which both avoids waste on the obvious cases
/// and removes the dependency on heuristic content detection for formats
/// whose first 8 KB can occasionally look text-like.
///
/// Kept as a sorted ASCII-lowercase list and matched case-insensitively
/// via `eq_ignore_ascii_case` (no allocation per file).
pub const BINARY_FILE_EXTENSIONS: &[&str] = &[
    // Compiled binaries / object code / libraries
    "a",
    "class",
    "dll",
    "dylib",
    "exe",
    "jar",
    "lib",
    "o",
    "obj",
    "pdb",
    "pyc",
    "pyo",
    "so",
    "wasm",
    "war",
    // Archives / compressed
    "7z",
    "br",
    "bz2",
    "gz",
    "lz",
    "lz4",
    "lzma",
    "rar",
    "tar",
    "tbz",
    "tbz2",
    "tgz",
    "txz",
    "xz",
    "z",
    "zip",
    "zst",
    // Disk images / installers / packages
    "apk",
    "deb",
    "dmg",
    "img",
    "ipa",
    "iso",
    "msi",
    "rpm",
    "vhd",
    "vmdk",
    // Images
    "bmp",
    "gif",
    "heic",
    "heif",
    "ico",
    "jp2",
    "jpe",
    "jpeg",
    "jpg",
    "png",
    "psd",
    "raw",
    "tif",
    "tiff",
    "webp",
    // Audio / video
    "aac",
    "aif",
    "aiff",
    "avi",
    "flac",
    "flv",
    "m4a",
    "m4v",
    "mid",
    "midi",
    "mka",
    "mkv",
    "mov",
    "mp3",
    "mp4",
    "mpeg",
    "mpg",
    "ogg",
    "opus",
    "wav",
    "webm",
    "wma",
    "wmv",
    // Office / compound documents
    "doc",
    "docx",
    "odp",
    "ods",
    "odt",
    "pdf",
    "ppt",
    "pptx",
    "rtf",
    "xls",
    "xlsx",
    // Databases
    "db",
    "mdb",
    "sqlite",
    "sqlite3",
    // Fonts
    "eot",
    "otf",
    "ttc",
    "ttf",
    "woff",
    "woff2",
    // ML / scientific data
    "ckpt",
    "h5",
    "hdf5",
    "msgpack",
    "npy",
    "npz",
    "onnx",
    "pb",
    "pickle",
    "pkl",
    "pt",
    "pth",
    "safetensors",
    "tflite",
    // Generic binary
    "bin",
    "dat",
    "swf",
];

/// True if `path`'s extension matches a known binary format.
pub fn has_binary_extension(path: Under<'_>) -> bool {
    // `HostPath::extension`, not `Path::extension`: for a remote path the
    // client's component rules can find the wrong last component.
    let Some(ext) = path.extension().and_then(|s| s.to_str()) else {
        return false;
    };
    BINARY_FILE_EXTENSIONS
        .iter()
        .any(|candidate| candidate.eq_ignore_ascii_case(ext))
}

/// True if a UTF-8/byte-level regex can meaningfully match content of
/// this encoding.  UTF-16/UTF-32 carry interleaved NUL bytes for ASCII
/// characters, so byte-regex search would never find a UTF-8 pattern in
/// them; correct support requires transcoding the chunk first, which we
/// don't do yet.  All single-byte ASCII-superset encodings (UTF-8,
/// Latin-1, Windows-12xx) and CJK encodings (lead+trail bytes ≥ 0x40)
/// match a UTF-8 pattern in their ASCII portion just fine.
fn is_byte_searchable_encoding(enc: crate::model::encoding::Encoding) -> bool {
    use crate::model::encoding::Encoding;
    !matches!(enc, Encoding::Utf16Le | Encoding::Utf16Be)
}

/// Search a file that is not open in the editor: load it into a
/// `TextBuffer`, as opening it would, and search that with the editor's
/// [`RegexSearch`](crate::model::buffer::RegexSearch) — the one search every
/// buffer search uses. The whole file is searched in one call (up to
/// `opts.max_matches`).
///
/// What is not text is skipped: known binary extensions, empty files, files
/// over [`MAX_PROJECT_SEARCH_FILE_SIZE`], and files whose bytes are binary,
/// in an encoding a byte regex cannot match, or hold a NUL anywhere.
pub fn default_search_file(
    fs: &dyn FileSystem,
    path: &HostPath,
    pattern: &str,
    opts: &FileSearchOptions,
) -> io::Result<Vec<SearchMatch>> {
    if has_binary_extension(fs.at(path)) {
        return Ok(vec![]);
    }
    let size = fs.metadata(path)?.size;
    if size == 0 || size > MAX_PROJECT_SEARCH_FILE_SIZE {
        return Ok(vec![]);
    }
    let contents = fs.read_file(path)?;
    let (encoding, is_binary) = crate::model::encoding::detect_encoding_or_binary(&contents, false);
    if is_binary || !is_byte_searchable_encoding(encoding) || contents.contains(&0) {
        return Ok(vec![]);
    }

    let query = opts.query(pattern)?;
    let mut buffer =
        crate::model::buffer::TextBuffer::from_bytes(contents, std::sync::Arc::new(NoopFileSystem));
    let len = buffer.len();
    crate::model::buffer::RegexSearch::new(&query, 0..len, &buffer)
        .with_lines(1)
        .run(&mut buffer, opts.max_matches)
        .map_err(io::Error::other)
}

// ============================================================================
// StdFileSystem Implementation
// ============================================================================

/// Standard filesystem implementation using `std::fs`
///
/// This is the default implementation for native builds.
#[derive(Debug, Clone, Copy, Default)]
pub struct StdFileSystem;

/// Whether [`StdFileSystem::replace_atomically`] must keep the file's
/// identity or may give it up.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Identity {
    /// Refuse to replace the file rather than lose it.
    Required,
    /// Keep what can be kept, replace the file regardless.
    BestEffort,
}

/// Setting a file's owner and extended attributes: what an atomic replace
/// does to carry them over to the new file. [`SystemAttributes`] makes the
/// real calls; tests substitute one that fails the way they do for a
/// non-root user (a group they aren't in) or for a system-managed attribute,
/// which a test environment can't be relied on to reproduce.
trait SetAttributes {
    #[cfg(unix)]
    fn chown(&self, path: &Path, uid: Option<u32>, gid: Option<u32>) -> io::Result<()>;
    #[cfg(unix)]
    fn set_xattr(&self, path: &Path, name: &std::ffi::OsStr, value: &[u8]) -> io::Result<()>;
}

/// The system's own [`SetAttributes`].
struct SystemAttributes;

impl SetAttributes for SystemAttributes {
    #[cfg(unix)]
    fn chown(&self, path: &Path, uid: Option<u32>, gid: Option<u32>) -> io::Result<()> {
        std::os::unix::fs::chown(path, uid, gid)
    }

    #[cfg(unix)]
    fn set_xattr(&self, path: &Path, name: &std::ffi::OsStr, value: &[u8]) -> io::Result<()> {
        xattr::set(path, name, value)
    }
}

impl StdFileSystem {
    /// Check if a file is hidden (platform-specific)
    fn is_hidden(path: &Path) -> bool {
        path.file_name()
            .and_then(|n| n.to_str())
            .is_some_and(|n| n.starts_with('.'))
    }

    /// Replace `path` with `data` via a temp file renamed over it, giving the
    /// temp file the original's permissions, owner, group and extended
    /// attributes first (issue #3348).
    ///
    /// With `identity` [`Identity::Required`], a replacement that wouldn't
    /// keep the file's identity — other hard links, or an owner/group/xattr
    /// that can't be carried over — fails with
    /// [`ReplaceError::IdentityNotPreserved`] and leaves `path` untouched;
    /// with [`Identity::BestEffort`] the file is replaced anyway. Owner and
    /// xattrs are set through `attrs`.
    #[cfg_attr(not(unix), allow(unused_variables))]
    fn replace_atomically(
        &self,
        path: &HostPath,
        data: &[u8],
        identity: Identity,
        attrs: &dyn SetAttributes,
    ) -> Result<(), ReplaceError> {
        let original = std::fs::metadata(path.as_path()).ok();
        #[cfg(unix)]
        if identity == Identity::Required
            && original
                .as_ref()
                .is_some_and(|m| std::os::unix::fs::MetadataExt::nlink(m) > 1)
        {
            // Renaming a new file over one with other hard links would leave
            // those links on the old content.
            return Err(ReplaceError::IdentityNotPreserved(IdentityLoss::HardLinks));
        }

        #[cfg(unix)]
        let mode = original.as_ref().map(|m| {
            Self::temp_file_mode(std::os::unix::fs::PermissionsExt::mode(&m.permissions()))
        });
        #[cfg(not(unix))]
        let mode = None;
        let (temp_path, mut file) = self.create_temp_file_with_mode(path, mode)?;
        let result = (|| {
            file.write_all(data)?;
            file.sync_all()?;
            drop(file);
            if let Some(ref meta) = original {
                #[cfg(unix)]
                if let Err(e) =
                    Self::copy_owner_and_xattrs(attrs, meta, path.as_path(), temp_path.as_path())
                {
                    if identity == Identity::Required {
                        return Err(ReplaceError::IdentityNotPreserved(
                            IdentityLoss::Attributes(e),
                        ));
                    }
                    tracing::debug!("Replacing {} without its owner/xattrs: {e}", path.display());
                }
                // Best-effort permission restore; rename will proceed regardless
                #[allow(clippy::let_underscore_must_use)]
                let _ = std::fs::set_permissions(temp_path.as_path(), meta.permissions());
            }
            Ok(self.rename(&temp_path, path)?)
        })();
        if result.is_err() {
            // Best-effort cleanup; the original error is what the caller needs
            #[allow(clippy::let_underscore_must_use)]
            let _ = self.remove_file(&temp_path);
        }
        result
    }

    /// Create a new, uniquely named temp file next to `path` for an atomic
    /// write-then-rename. On unix it is created with at most the permission
    /// bits of `mode` (the file it will replace), not the umask default. The new content is written before
    /// the original's permissions are copied over, and a file created e.g.
    /// 0644 next to a 0600 original could be opened by anyone in between
    /// and read through that handle afterwards.
    #[cfg_attr(not(unix), allow(unused_variables))]
    fn create_temp_file_with_mode(
        &self,
        path: &HostPath,
        mode: Option<u32>,
    ) -> io::Result<(HostPathBuf, Box<dyn FileWriter>)> {
        retry_on_name_clash(|| {
            let temp_path = self.temp_path_for(path);
            let mut options = std::fs::OpenOptions::new();
            options.write(true).create_new(true);
            #[cfg(unix)]
            if let Some(mode) = mode {
                std::os::unix::fs::OpenOptionsExt::mode(&mut options, mode & 0o777);
            }
            let file = options.open(temp_path.as_path())?;
            Ok((
                temp_path,
                Box::new(StdFileWriter(file)) as Box<dyn FileWriter>,
            ))
        })
    }

    /// The mode to create a save's temp file with, given the original's: its
    /// permission bits, plus owner read and write. Linux lets only a process
    /// that may write a file set its `user.*` xattrs (and read them only if
    /// it may read it), so a temp file created e.g. 0444 like a read-only
    /// original would silently lose them in [`Self::copy_owner_and_xattrs`].
    /// Adding owner bits exposes nothing — the owner could chmod the file
    /// anyway — and the original's exact mode is set once the xattrs are.
    #[cfg(unix)]
    fn temp_file_mode(original_mode: u32) -> u32 {
        (original_mode & 0o777) | 0o600
    }

    /// Give `temp` the owner, group and extended attributes (on Linux these
    /// include POSIX ACLs) of `original`, which describes `path`, so renaming
    /// it over `path` doesn't change them (issue #3348).
    ///
    /// Fails only when the owner/group can't be set (e.g. a group the user
    /// isn't a member of) or an xattr can't be copied for an unexpected
    /// reason. An attribute this process may not set is skipped rather than
    /// giving up the atomic save for all of them (see
    /// [`Self::xattr_error_drops_only_the_attribute`]), and content-bound
    /// attributes are never copied (see [`Self::xattr_is_content_bound`]).
    #[cfg(unix)]
    fn copy_owner_and_xattrs(
        attrs: &dyn SetAttributes,
        original: &std::fs::Metadata,
        path: &Path,
        temp: &Path,
    ) -> io::Result<()> {
        use std::os::unix::fs::MetadataExt;
        let created = std::fs::metadata(temp)?;
        let uid = (created.uid() != original.uid()).then_some(original.uid());
        let gid = (created.gid() != original.gid()).then_some(original.gid());
        if uid.is_some() || gid.is_some() {
            attrs.chown(temp, uid, gid)?;
        }

        let names = match xattr::list_deref(path) {
            Ok(names) => names,
            // Nothing to carry over on a filesystem without xattrs.
            Err(e) if e.kind() == io::ErrorKind::Unsupported => return Ok(()),
            Err(e) => return Err(e),
        };
        for name in names {
            if Self::xattr_is_content_bound(&name) {
                continue;
            }
            let copied = xattr::get_deref(path, &name).and_then(|value| {
                let Some(value) = value else {
                    return Ok(());
                };
                // A new file often already has the same label/ACL; setting it
                // again could need privileges the save doesn't otherwise need.
                if xattr::get(temp, &name)?.as_deref() != Some(value.as_slice()) {
                    attrs.set_xattr(temp, &name, &value)?;
                }
                Ok(())
            });
            match copied {
                Ok(()) => {}
                Err(e) if Self::xattr_error_drops_only_the_attribute(&e) => {
                    tracing::debug!(
                        "Not carrying xattr {:?} of {} over to the saved file: {e}",
                        name,
                        path.display()
                    );
                }
                Err(e) => return Err(e),
            }
        }
        Ok(())
    }

    /// Extended attributes that vouch for the file's *content*, so must not
    /// be carried over to new content: a file capability
    /// (`security.capability`) would hand its privileges to whatever was
    /// just written, and IMA/EVM hashes and signatures (`security.ima`,
    /// `security.evm`) describe the old bytes.
    #[cfg(unix)]
    fn xattr_is_content_bound(name: &std::ffi::OsStr) -> bool {
        matches!(
            name.to_str(),
            Some("security.capability" | "security.ima" | "security.evm")
        )
    }

    /// Whether an error reading or setting one xattr just means that
    /// attribute can't be carried over, rather than that the save can't be
    /// made atomic: one this process may not set (EPERM/EACCES — e.g.
    /// system-managed attributes on macOS, or an SELinux policy) or one the
    /// filesystem can't hold (ENOTSUP). Falling back to an in-place write for
    /// those would make nearly every save on such a system non-atomic.
    #[cfg(unix)]
    fn xattr_error_drops_only_the_attribute(e: &io::Error) -> bool {
        e.kind() == io::ErrorKind::Unsupported
            || e.raw_os_error().is_some_and(|code| {
                code == libc::EPERM
                    || code == libc::EACCES
                    || code == libc::ENOTSUP
                    || code == libc::EOPNOTSUPP
            })
    }

    /// Get the current user's effective UID and all group IDs (primary + supplementary).
    #[cfg(unix)]
    pub fn current_user_groups() -> (u32, Vec<u32>) {
        // SAFETY: these libc calls are always safe and have no failure modes
        let euid = unsafe { libc::geteuid() };
        let egid = unsafe { libc::getegid() };
        let mut groups = vec![egid];

        // Get supplementary groups
        let ngroups = unsafe { libc::getgroups(0, std::ptr::null_mut()) };
        if ngroups > 0 {
            let mut sup_groups = vec![0 as libc::gid_t; ngroups as usize];
            let n = unsafe { libc::getgroups(ngroups, sup_groups.as_mut_ptr()) };
            if n > 0 {
                sup_groups.truncate(n as usize);
                for g in sup_groups {
                    if g != egid {
                        groups.push(g);
                    }
                }
            }
        }

        (euid, groups)
    }

    /// Ask the kernel whether the effective user can write to `path`.
    ///
    /// Uses `faccessat(AT_FDCWD, path, W_OK, AT_EACCESS)`, which respects POSIX
    /// ACLs, capabilities, and read-only mounts — all of which a manual mode-bit
    /// check would miss. Returns `None` if the path can't be encoded as a
    /// C string; callers should fall back to mode-bit checks in that case.
    #[cfg(unix)]
    fn kernel_writable(path: &Path) -> Option<bool> {
        use std::os::unix::ffi::OsStrExt;
        let c_path = std::ffi::CString::new(path.as_os_str().as_bytes()).ok()?;
        // SAFETY: c_path is a valid NUL-terminated C string for the lifetime of
        // this call; AT_FDCWD, W_OK and AT_EACCESS are well-defined constants.
        let rc = unsafe {
            libc::faccessat(
                libc::AT_FDCWD,
                c_path.as_ptr(),
                libc::W_OK,
                libc::AT_EACCESS,
            )
        };
        Some(rc == 0)
    }

    /// `FileMetadata` for a walked entry without [`Self::build_metadata`]'s
    /// per-entry `faccessat`; `is_readonly` comes from the mode bits instead.
    #[cfg(unix)]
    fn build_metadata_for_walk(
        path: &Path,
        meta: &std::fs::Metadata,
        euid: u32,
        groups: &[u32],
    ) -> FileMetadata {
        use std::os::unix::fs::MetadataExt;
        let permissions = FilePermissions::from_std(meta.permissions());
        let is_readonly = permissions.is_readonly_for_user(euid, meta.uid(), meta.gid(), groups);
        FileMetadata {
            size: meta.len(),
            modified: meta.modified().ok(),
            permissions: Some(permissions),
            is_hidden: Self::is_hidden(path),
            is_readonly,
            uid: Some(meta.uid()),
            gid: Some(meta.gid()),
        }
    }

    /// Build FileMetadata from std::fs::Metadata
    fn build_metadata(path: &Path, meta: &std::fs::Metadata) -> FileMetadata {
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            let file_uid = meta.uid();
            let file_gid = meta.gid();
            let permissions = FilePermissions::from_std(meta.permissions());
            // Prefer the kernel's view (respects POSIX ACLs, capabilities,
            // read-only mounts); fall back to mode bits if the syscall can't
            // be issued for this path.
            let is_readonly = match Self::kernel_writable(path) {
                Some(writable) => !writable,
                None => {
                    let (euid, user_groups) = Self::current_user_groups();
                    permissions.is_readonly_for_user(euid, file_uid, file_gid, &user_groups)
                }
            };
            FileMetadata {
                size: meta.len(),
                modified: meta.modified().ok(),
                permissions: Some(permissions),
                is_hidden: Self::is_hidden(path),
                is_readonly,
                uid: Some(file_uid),
                gid: Some(file_gid),
            }
        }
        #[cfg(not(unix))]
        {
            FileMetadata {
                size: meta.len(),
                modified: meta.modified().ok(),
                permissions: Some(FilePermissions::from_std(meta.permissions())),
                is_hidden: Self::is_hidden(path),
                is_readonly: meta.permissions().readonly(),
            }
        }
    }
}

impl FileSystem for StdFileSystem {
    /// Not a guess: this filesystem *is* the local one.
    fn style(&self) -> PathStyle {
        PathStyle::host()
    }

    // File Content Operations
    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
        let path = path.as_path();
        let data = std::fs::read(path)?;
        crate::counters::global().inc_disk_bytes_read(data.len() as u64);
        Ok(data)
    }

    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
        let path = path.as_path();
        let mut file = std::fs::File::open(path)?;
        file.seek(io::SeekFrom::Start(offset))?;
        let mut buffer = vec![0u8; len];
        file.read_exact(&mut buffer)?;
        crate::counters::global().inc_disk_bytes_read(len as u64);
        Ok(buffer)
    }

    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
        let path = path.as_path();
        match self.replace_atomically(
            path.as_host(),
            data,
            Identity::BestEffort,
            &SystemAttributes,
        ) {
            Ok(()) => Ok(()),
            Err(ReplaceError::Io(e)) => Err(e),
            // Not produced with `BestEffort`.
            Err(e @ ReplaceError::IdentityNotPreserved(_)) => Err(io::Error::other(e)),
        }
    }

    fn replace_file_preserving_identity(
        &self,
        path: &HostPath,
        data: &[u8],
    ) -> Result<(), ReplaceError> {
        let path = path.as_path();
        self.replace_atomically(path.as_host(), data, Identity::Required, &SystemAttributes)
    }

    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        let file = std::fs::File::create(path)?;
        Ok(Box::new(StdFileWriter(file)))
    }

    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        let file = std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(path)?;
        Ok(Box::new(StdFileWriter(file)))
    }

    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
        Ok(Box::new(StdFileWriter(options.open(path)?)))
    }

    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        let path = path.as_path();
        let file = std::fs::File::open(path)?;
        Ok(Box::new(StdFileReader(file)))
    }

    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        let file = std::fs::OpenOptions::new()
            .write(true)
            .truncate(true)
            .open(path)?;
        Ok(Box::new(StdFileWriter(file)))
    }

    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        let path = path.as_path();
        let file = std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(path)?;
        Ok(Box::new(StdFileWriter(file)))
    }

    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
        let path = path.as_path();
        let file = std::fs::OpenOptions::new().write(true).open(path)?;
        file.set_len(len)
    }

    // File Operations
    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
        rename_when_free(from.as_path(), to.as_path())
    }

    fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
        let from = from.as_path();
        let to = to.as_path();
        std::fs::copy(from, to)
    }

    fn remove_file(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        std::fs::remove_file(path)
    }

    fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        std::fs::remove_dir(path)
    }

    // Metadata Operations
    fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path = path.as_path();
        let meta = std::fs::metadata(path)?;
        Ok(Self::build_metadata(path, &meta))
    }

    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path = path.as_path();
        let meta = std::fs::symlink_metadata(path)?;
        Ok(Self::build_metadata(path, &meta))
    }

    fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
        let path = path.as_path();
        Ok(std::fs::metadata(path)?.is_dir())
    }

    fn is_file(&self, path: &HostPath) -> io::Result<bool> {
        let path = path.as_path();
        Ok(std::fs::metadata(path)?.is_file())
    }

    fn set_permissions(&self, path: &HostPath, permissions: &FilePermissions) -> io::Result<()> {
        let path = path.as_path();
        std::fs::set_permissions(path, permissions.to_std())
    }

    // Directory Operations
    fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
        let path = path.as_path();
        let mut entries = Vec::new();
        for entry in std::fs::read_dir(path)? {
            let entry = entry?;
            let path = entry.path();
            let name = entry.file_name().to_string_lossy().into_owned();
            let file_type = entry.file_type()?;

            let entry_type = if file_type.is_dir() {
                EntryType::Directory
            } else if file_type.is_symlink() {
                EntryType::Symlink
            } else {
                EntryType::File
            };

            let mut dir_entry =
                DirEntry::new(HostPathBuf::from_path_buf(path.clone()), name, entry_type);

            // For symlinks, check if target is a directory
            if file_type.is_symlink() {
                dir_entry.symlink_target_is_dir = std::fs::metadata(&path)
                    .map(|m| m.is_dir())
                    .unwrap_or(false);
            }

            entries.push(dir_entry);
        }
        Ok(entries)
    }

    fn create_dir(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        std::fs::create_dir(path)
    }

    fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
        let path = path.as_path();
        std::fs::create_dir_all(path)
    }

    // Path Operations
    fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
        canonical_path(path.as_path()).map(HostPathBuf::from_path_buf)
    }

    // Utility
    fn current_uid(&self) -> u32 {
        #[cfg(all(unix, feature = "runtime"))]
        {
            // SAFETY: getuid() is a simple syscall with no arguments
            unsafe { libc::getuid() }
        }
        #[cfg(not(all(unix, feature = "runtime")))]
        {
            0
        }
    }

    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        let path = path.as_path();
        use crate::process_hidden::HideWindow;
        use std::process::{Command, Stdio};

        // Write data via sudo tee
        let mut child = Command::new("sudo")
            .args(["tee", &path.to_string_lossy()])
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .hide_window()
            .spawn()
            .map_err(|e| io::Error::other(format!("failed to spawn sudo: {}", e)))?;

        if let Some(mut stdin) = child.stdin.take() {
            use std::io::Write;
            stdin.write_all(data)?;
        }

        let output = child.wait_with_output()?;
        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr);
            return Err(io::Error::new(
                io::ErrorKind::PermissionDenied,
                format!("sudo tee failed: {}", stderr.trim()),
            ));
        }

        // Set permissions via sudo chmod
        if let Some(mode) = mode {
            let status = Command::new("sudo")
                .args(["chmod", &format!("{:o}", mode), &path.to_string_lossy()])
                .hide_window()
                .status()?;
            if !status.success() {
                return Err(io::Error::other("sudo chmod failed"));
            }
        }

        // Set ownership via sudo chown
        if let Some((uid, gid)) = owner {
            let status = Command::new("sudo")
                .args([
                    "chown",
                    &format!("{}:{}", uid, gid),
                    &path.to_string_lossy(),
                ])
                .hide_window()
                .status()?;
            if !status.success() {
                return Err(io::Error::other("sudo chown failed"));
            }
        }

        Ok(())
    }

    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &FileSearchOptions,
    ) -> io::Result<Vec<SearchMatch>> {
        let path = path.as_path();
        default_search_file(self, path.as_host(), pattern, opts)
    }

    fn walk(
        &self,
        root: &HostPath,
        opts: &WalkOptions<'_>,
        cancel: &std::sync::atomic::AtomicBool,
        on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
    ) -> io::Result<()> {
        let root = root.as_path();
        // (dir, depth); depth 1 is a direct child of root.
        let mut stack = vec![(root.to_path_buf(), 1usize)];
        let mut yielded = 0usize;
        // Resolved once for the whole walk; it is three syscalls.
        #[cfg(unix)]
        let user = std::sync::LazyLock::new(Self::current_user_groups);

        while let Some((dir, depth)) = stack.pop() {
            if cancel.load(std::sync::atomic::Ordering::Relaxed) {
                return Ok(());
            }
            if depth > opts.max_depth {
                continue;
            }

            // `std::fs::read_dir` directly, not `self.read_dir()`, which collects into a Vec.
            let iter = match std::fs::read_dir(&dir) {
                Ok(it) => it,
                Err(_) => continue,
            };

            for entry in iter {
                if cancel.load(std::sync::atomic::Ordering::Relaxed) {
                    return Ok(());
                }
                let Ok(entry) = entry else { continue };
                let name = entry.file_name();
                let name_str = name.to_string_lossy();

                if !opts.include_hidden && name_str.starts_with('.') {
                    continue;
                }
                let Ok(file_type) = entry.file_type() else {
                    continue;
                };
                let path = entry.path();
                let entry_type = if file_type.is_dir() {
                    EntryType::Directory
                } else if file_type.is_symlink() {
                    EntryType::Symlink
                } else {
                    EntryType::File
                };
                let is_dir = entry_type == EntryType::Directory;

                let report = !is_dir || opts.include_dirs;
                if report {
                    let Some(rel_str) = self.at(path.as_host()).rel_to(root.as_host()) else {
                        continue;
                    };
                    // `DirEntry::metadata` is a real `stat`; hence the syscall-free builder.
                    let metadata = entry.metadata().ok().map_or_else(
                        || FileMetadata::new(0),
                        |meta| {
                            #[cfg(unix)]
                            {
                                let (euid, groups) = &*user;
                                Self::build_metadata_for_walk(&path, &meta, *euid, groups)
                            }
                            #[cfg(not(unix))]
                            {
                                Self::build_metadata(&path, &meta)
                            }
                        },
                    );
                    if !on_entry(WalkEntry {
                        path: path.as_host(),
                        rel: &rel_str,
                        entry_type,
                        metadata,
                    }) {
                        return Ok(());
                    }
                    yielded += 1;
                    if yielded >= opts.max_entries {
                        return Ok(());
                    }
                }

                if is_dir && !opts.skip_dirs.contains(&name_str.as_ref()) {
                    stack.push((path, depth + 1));
                }
            }
        }
        Ok(())
    }
}

// ============================================================================
// NoopFileSystem Implementation
// ============================================================================

/// No-op filesystem that returns errors for all operations
///
/// Used as a placeholder or in WASM builds where a VirtualFileSystem
/// should be used instead.
#[derive(Debug, Clone, Copy, Default)]
pub struct NoopFileSystem;

impl NoopFileSystem {
    fn unsupported<T>() -> io::Result<T> {
        Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "Filesystem not available",
        ))
    }
}

impl FileSystem for NoopFileSystem {
    /// Stands in for the local filesystem, so it reads paths the same way.
    fn style(&self) -> PathStyle {
        PathStyle::host()
    }

    fn read_file(&self, _path: &HostPath) -> io::Result<Vec<u8>> {
        Self::unsupported()
    }

    fn read_range(&self, _path: &HostPath, _offset: u64, _len: usize) -> io::Result<Vec<u8>> {
        Self::unsupported()
    }

    fn write_file(&self, _path: &HostPath, _data: &[u8]) -> io::Result<()> {
        Self::unsupported()
    }

    fn create_file(&self, _path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Self::unsupported()
    }

    fn create_new_file(&self, _path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Self::unsupported()
    }

    fn create_new_private_file(&self, _path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Self::unsupported()
    }

    fn open_file(&self, _path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        Self::unsupported()
    }

    fn open_file_for_write(&self, _path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Self::unsupported()
    }

    fn open_file_for_append(&self, _path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Self::unsupported()
    }

    fn set_file_length(&self, _path: &HostPath, _len: u64) -> io::Result<()> {
        Self::unsupported()
    }

    fn rename(&self, _from: &HostPath, _to: &HostPath) -> io::Result<()> {
        Self::unsupported()
    }

    fn copy(&self, _from: &HostPath, _to: &HostPath) -> io::Result<u64> {
        Self::unsupported()
    }

    fn remove_file(&self, _path: &HostPath) -> io::Result<()> {
        Self::unsupported()
    }

    fn remove_dir(&self, _path: &HostPath) -> io::Result<()> {
        Self::unsupported()
    }

    fn metadata(&self, _path: &HostPath) -> io::Result<FileMetadata> {
        Self::unsupported()
    }

    fn symlink_metadata(&self, _path: &HostPath) -> io::Result<FileMetadata> {
        Self::unsupported()
    }

    fn is_dir(&self, _path: &HostPath) -> io::Result<bool> {
        Self::unsupported()
    }

    fn is_file(&self, _path: &HostPath) -> io::Result<bool> {
        Self::unsupported()
    }

    fn set_permissions(&self, _path: &HostPath, _permissions: &FilePermissions) -> io::Result<()> {
        Self::unsupported()
    }

    fn read_dir(&self, _path: &HostPath) -> io::Result<Vec<DirEntry>> {
        Self::unsupported()
    }

    fn create_dir(&self, _path: &HostPath) -> io::Result<()> {
        Self::unsupported()
    }

    fn create_dir_all(&self, _path: &HostPath) -> io::Result<()> {
        Self::unsupported()
    }

    fn canonicalize(&self, _path: &HostPath) -> io::Result<HostPathBuf> {
        Self::unsupported()
    }

    fn current_uid(&self) -> u32 {
        0
    }

    fn search_file(
        &self,
        _path: &HostPath,
        _pattern: &str,
        _opts: &FileSearchOptions,
    ) -> io::Result<Vec<SearchMatch>> {
        Self::unsupported()
    }

    fn sudo_write(
        &self,
        _path: &HostPath,
        _data: &[u8],
        _mode: Option<u32>,
        _owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        Self::unsupported()
    }

    fn walk(
        &self,
        _root: &HostPath,
        _opts: &WalkOptions<'_>,
        _cancel: &std::sync::atomic::AtomicBool,
        _on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
    ) -> io::Result<()> {
        Self::unsupported()
    }
}

// ============================================================================
// Tests
// ============================================================================

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;
    use tempfile::NamedTempFile;

    /// A file another process holds without letting it be moved (as an
    /// antivirus scan of a file just written does, now and then, on
    /// Windows) is moved once it is let go: the explorer's rename of a
    /// folder failed with "being used by another process" on CI.
    #[cfg(windows)]
    #[test]
    fn a_rename_waits_for_a_file_held_open_to_be_let_go() {
        use std::os::windows::fs::OpenOptionsExt;
        let dir = tempfile::tempdir().unwrap();
        let from = dir.path().join("inner.txt");
        let to = dir.path().join("renamed.txt");
        std::fs::write(&from, "orig\n").unwrap();
        // Held with no sharing at all: Windows refuses the move outright.
        let held = std::fs::OpenOptions::new()
            .read(true)
            .share_mode(0)
            .open(&from)
            .unwrap();
        assert_eq!(
            std::fs::rename(&from, &to).unwrap_err().raw_os_error(),
            Some(32)
        );
        // Let go of a moment later, while the rename waits — however long
        // that moment turns out to be on a busy runner: the test's rename is
        // given an hour, not the two seconds the editor's is.
        let letting_go = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(100));
            drop(held);
        });
        rename_when_free_within(&from, &to, std::time::Duration::from_secs(3600)).unwrap();
        letting_go.join().unwrap();
        assert!(to.exists() && !from.exists());
    }

    /// [`SetAttributes`] whose `chown` fails with EPERM, as it does for a
    /// non-root user and a group they aren't in.
    #[cfg(unix)]
    struct ChownDenied;

    #[cfg(unix)]
    impl SetAttributes for ChownDenied {
        fn chown(&self, _path: &Path, _uid: Option<u32>, _gid: Option<u32>) -> io::Result<()> {
            Err(io::Error::from_raw_os_error(libc::EPERM))
        }
        fn set_xattr(&self, path: &Path, name: &std::ffi::OsStr, value: &[u8]) -> io::Result<()> {
            SystemAttributes.set_xattr(path, name, value)
        }
    }

    /// [`SetAttributes`] that may not set the xattr it names (EPERM), as for
    /// attributes the system manages.
    #[cfg(unix)]
    struct XattrDenied(&'static str);

    #[cfg(unix)]
    impl SetAttributes for XattrDenied {
        fn chown(&self, path: &Path, uid: Option<u32>, gid: Option<u32>) -> io::Result<()> {
            SystemAttributes.chown(path, uid, gid)
        }
        fn set_xattr(&self, path: &Path, name: &std::ffi::OsStr, value: &[u8]) -> io::Result<()> {
            if name == self.0 {
                return Err(io::Error::from_raw_os_error(libc::EPERM));
            }
            SystemAttributes.set_xattr(path, name, value)
        }
    }

    #[test]
    fn test_std_filesystem_read_write() {
        let fs = StdFileSystem;
        let mut temp = NamedTempFile::new().unwrap();
        let path = temp.path().to_path_buf();

        std::io::Write::write_all(&mut temp, b"Hello, World!").unwrap();
        std::io::Write::flush(&mut temp).unwrap();

        let content = fs.read_file(path.as_host()).unwrap();
        assert_eq!(content, b"Hello, World!");

        let range = fs.read_range(path.as_host(), 7, 5).unwrap();
        assert_eq!(range, b"World");

        let meta = fs.metadata(path.as_host()).unwrap();
        assert_eq!(meta.size, 13);
    }

    #[test]
    fn test_noop_filesystem() {
        let fs = NoopFileSystem;
        let path = Path::new("/some/path");

        assert!(fs.read_file(path.as_host()).is_err());
        assert!(fs.read_range(path.as_host(), 0, 10).is_err());
        assert!(fs.write_file(path.as_host(), b"data").is_err());
        assert!(fs.metadata(path.as_host()).is_err());
        assert!(fs.read_dir(path.as_host()).is_err());
    }

    #[test]
    fn test_create_and_write_file() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");

        {
            let mut writer = fs.create_file(path.as_host()).unwrap();
            writer.write_all(b"test content").unwrap();
            writer.sync_all().unwrap();
        }

        let content = fs.read_file(path.as_host()).unwrap();
        assert_eq!(content, b"test content");
    }

    #[test]
    fn test_read_dir() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();

        // Create some files and directories
        fs.create_dir(temp_dir.path().join("subdir").as_host())
            .unwrap();
        fs.write_file(temp_dir.path().join("file1.txt").as_host(), b"content1")
            .unwrap();
        fs.write_file(temp_dir.path().join("file2.txt").as_host(), b"content2")
            .unwrap();

        let entries = fs.read_dir(temp_dir.path().as_host()).unwrap();
        assert_eq!(entries.len(), 3);

        let names: Vec<_> = entries.iter().map(|e| e.name.as_str()).collect();
        assert!(names.contains(&"subdir"));
        assert!(names.contains(&"file1.txt"));
        assert!(names.contains(&"file2.txt"));
    }

    #[test]
    fn test_dir_entry_types() {
        let file = DirEntry::new(
            HostPathBuf::from_path_buf(PathBuf::from("/file")),
            "file".to_string(),
            EntryType::File,
        );
        assert!(file.is_file());
        assert!(!file.is_dir());

        let dir = DirEntry::new(
            HostPathBuf::from_path_buf(PathBuf::from("/dir")),
            "dir".to_string(),
            EntryType::Directory,
        );
        assert!(dir.is_dir());
        assert!(!dir.is_file());

        let link_to_dir = DirEntry::new_symlink(
            HostPathBuf::from_path_buf(PathBuf::from("/link")),
            "link".to_string(),
            true,
        );
        assert!(link_to_dir.is_symlink());
        assert!(link_to_dir.is_dir());
    }

    #[test]
    fn test_metadata_builder() {
        let meta = FileMetadata::default()
            .with_hidden(true)
            .with_readonly(true);
        assert!(meta.is_hidden);
        assert!(meta.is_readonly);
    }

    #[test]
    fn test_atomic_write() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("atomic_test.txt");

        fs.write_file(path.as_host(), b"initial").unwrap();
        assert_eq!(fs.read_file(path.as_host()).unwrap(), b"initial");

        fs.write_file(path.as_host(), b"updated").unwrap();
        assert_eq!(fs.read_file(path.as_host()).unwrap(), b"updated");
    }

    /// Issue #3377: the atomic-write temp file used to be `path.with_extension("tmp")`,
    /// so saving `foo.txt` overwrote and then renamed away an unrelated `foo.tmp`.
    #[test]
    fn atomic_write_leaves_unrelated_sibling_tmp_file_alone() {
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let unrelated = dir.path().join("foo.tmp");
        std::fs::write(&unrelated, b"IMPORTANT DATA\n").unwrap();
        let path = dir.path().join("foo.txt");
        std::fs::write(&path, b"hello\n").unwrap();

        fs.write_file(path.as_host(), b"hello, edited\n").unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"hello, edited\n");
        assert_eq!(std::fs::read(&unrelated).unwrap(), b"IMPORTANT DATA\n");
        // The temp file itself must not be left behind.
        let mut names: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        names.sort();
        assert_eq!(names, ["foo.tmp", "foo.txt"]);
    }

    /// An owner/group for `path` that differs from what a file this process
    /// creates would get, and that this process is allowed to set: any ids as
    /// root, otherwise our own uid plus a supplementary group. `None` when the
    /// environment has no such group (non-root with a single group).
    #[cfg(unix)]
    fn foreign_owner_for(path: &Path) -> Option<(u32, u32)> {
        use std::os::unix::fs::MetadataExt;
        let meta = std::fs::metadata(path).unwrap();
        let (euid, groups) = StdFileSystem::current_user_groups();
        if euid == 0 {
            let other = |id: u32| if id == 4242 { 4243 } else { 4242 };
            return Some((other(meta.uid()), other(meta.gid())));
        }
        groups
            .into_iter()
            .find(|&g| g != meta.gid())
            .map(|g| (meta.uid(), g))
    }

    /// Issue #3348: an atomic save replaced the file with a temp file created
    /// by the saving process, so the file's group (and, as root, its owner)
    /// became the saver's.
    #[cfg(unix)]
    #[test]
    fn atomic_write_preserves_owner_and_group() {
        use std::os::unix::fs::MetadataExt;
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("owned.txt");
        std::fs::write(&path, b"line one\n").unwrap();
        let Some((uid, gid)) = foreign_owner_for(&path) else {
            eprintln!("skipping: no second group available to test with");
            return;
        };
        std::os::unix::fs::chown(&path, Some(uid), Some(gid)).unwrap();
        fs.set_permissions(path.as_host(), &FilePermissions::from_mode(0o664))
            .unwrap();

        fs.write_file(path.as_host(), b"line one\nline two\n")
            .unwrap();

        let meta = std::fs::metadata(&path).unwrap();
        assert_eq!(std::fs::read(&path).unwrap(), b"line one\nline two\n");
        assert_eq!((meta.uid(), meta.gid()), (uid, gid));
        assert_eq!(meta.mode() & 0o7777, 0o664);
    }

    /// Issue #3348: replacing the file via rename detached it from its other
    /// hard links, which kept the old content. A save must not do that, so
    /// the identity-preserving replace refuses, leaving the file untouched.
    #[cfg(unix)]
    #[test]
    fn replace_refuses_to_break_hard_links() {
        use std::os::unix::fs::MetadataExt;
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("a.txt");
        let link = dir.path().join("b.txt");
        std::fs::write(&path, b"old\n").unwrap();
        std::fs::hard_link(&path, &link).unwrap();
        let ino = std::fs::metadata(&path).unwrap().ino();

        let result = fs.replace_file_preserving_identity(path.as_host(), b"new\n");

        assert!(
            matches!(
                result,
                Err(ReplaceError::IdentityNotPreserved(IdentityLoss::HardLinks))
            ),
            "{result:?}"
        );
        assert_eq!(std::fs::read(&path).unwrap(), b"old\n");
        assert_eq!(std::fs::metadata(&path).unwrap().ino(), ino);
        let names: Vec<_> = std::fs::read_dir(dir.path()).unwrap().collect();
        assert_eq!(names.len(), 2, "no temp file may be left behind");
    }

    /// The editor's own files (config, workspace, recovery data) are written
    /// with `write_file`, which replaces the file atomically even when that
    /// detaches it from other hard links, as it always has.
    #[cfg(unix)]
    #[test]
    fn write_file_replaces_a_hard_linked_file() {
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("a.txt");
        let link = dir.path().join("b.txt");
        std::fs::write(&path, b"old\n").unwrap();
        std::fs::hard_link(&path, &link).unwrap();

        fs.write_file(path.as_host(), b"new\n").unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
        assert_eq!(std::fs::read(&link).unwrap(), b"old\n");
    }

    /// Issue #3348: saving a file with other hard links must update all of
    /// them — the save writes it in place, keeping its inode, and cleans up
    /// the copy it staged in the recovery dir.
    #[cfg(unix)]
    #[test]
    fn save_keeps_hard_links_together() {
        use std::os::unix::fs::MetadataExt;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("a.txt");
        let link = dir.path().join("b.txt");
        std::fs::write(&path, b"old\n").unwrap();
        std::fs::hard_link(&path, &link).unwrap();
        let ino = std::fs::metadata(&path).unwrap().ino();
        let recovery_dir = tempfile::tempdir().unwrap();

        let fs: std::sync::Arc<dyn FileSystem + Send + Sync> = std::sync::Arc::new(StdFileSystem);
        let mut buffer =
            crate::model::buffer::TextBuffer::load_from_file(&path, 1 << 20, fs).unwrap();
        buffer.insert_bytes(0, b"NEW ".to_vec());
        buffer.save(recovery_dir.path()).unwrap();

        assert_eq!(std::fs::read(&link).unwrap(), b"NEW old\n");
        let meta = std::fs::metadata(&path).unwrap();
        assert_eq!(meta.ino(), ino);
        assert_eq!(meta.nlink(), 2);
        let staged: Vec<_> = std::fs::read_dir(recovery_dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert!(staged.is_empty(), "left behind: {staged:?}");
    }

    /// Issue #3348: extended attributes (and, on Linux, POSIX ACLs, which are
    /// stored as xattrs) of the original file were dropped by the atomic replace.
    #[cfg(unix)]
    #[test]
    fn atomic_write_preserves_extended_attributes() {
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tagged.txt");
        std::fs::write(&path, b"old\n").unwrap();
        if let Err(e) = xattr::set(&path, "user.fresh_test", b"kept") {
            eprintln!("skipping: user xattrs unsupported here ({e})");
            return;
        }

        fs.write_file(path.as_host(), b"new\n").unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
        assert_eq!(
            xattr::get(&path, "user.fresh_test").unwrap().as_deref(),
            Some(&b"kept"[..])
        );
    }

    /// A read-only file's `user.*` xattrs survive a save: Linux lets only a
    /// process that may write a file set them, so a temp file created with
    /// the original's 0444 lost every one of them.
    ///
    /// Root may write any file, so as root this drops the capabilities that
    /// let it, for the test's own thread only (capabilities are per-thread on
    /// Linux; a raw `capset` doesn't broadcast to the others).
    #[cfg(unix)]
    #[test]
    fn atomic_write_preserves_extended_attributes_of_a_read_only_file() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("readonly.txt");
        std::fs::write(&path, b"old\n").unwrap();
        if let Err(e) = xattr::set(&path, "user.fresh_test", b"kept") {
            eprintln!("skipping: user xattrs unsupported here ({e})");
            return;
        }
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o444)).unwrap();

        let thread_path = path.clone();
        let saved = std::thread::spawn(move || {
            // SAFETY: geteuid has no failure modes.
            if unsafe { libc::geteuid() } == 0 && !drop_file_access_overrides_on_this_thread() {
                return None;
            }
            Some(StdFileSystem.write_file(thread_path.as_host(), b"new\n"))
        })
        .join()
        .unwrap();
        let Some(saved) = saved else {
            eprintln!("skipping: running as root and can't drop CAP_DAC_OVERRIDE");
            return;
        };
        saved.unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
        let mode = std::fs::metadata(&path).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o444, "the exact mode is restored");
        assert_eq!(
            xattr::get(&path, "user.fresh_test").unwrap().as_deref(),
            Some(&b"kept"[..])
        );
    }

    /// A recovery directory the user can't write (e.g. under `su` with
    /// `$HOME` still another user's) made saving a hard-linked file fail with
    /// the staging error, a `PermissionDenied` that the buffer then reported
    /// as the *file* needing sudo. The file itself is writable, so it is
    /// written in place without a staged copy.
    #[cfg(unix)]
    #[test]
    fn save_of_hard_linked_file_does_not_need_sudo_when_staging_is_denied() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("a.txt");
        let link = dir.path().join("b.txt");
        std::fs::write(&path, b"old\n").unwrap();
        std::fs::hard_link(&path, &link).unwrap();
        let data_dir = tempfile::tempdir().unwrap();
        let recovery_dir = data_dir.path().join("recovery");
        std::fs::create_dir(&recovery_dir).unwrap();
        std::fs::set_permissions(&recovery_dir, std::fs::Permissions::from_mode(0o555)).unwrap();

        let (thread_path, thread_recovery_dir) = (path.clone(), recovery_dir.clone());
        let saved = std::thread::spawn(move || {
            // SAFETY: geteuid has no failure modes.
            if unsafe { libc::geteuid() } == 0 && !drop_file_access_overrides_on_this_thread() {
                return None;
            }
            let fs: std::sync::Arc<dyn FileSystem + Send + Sync> =
                std::sync::Arc::new(StdFileSystem);
            let mut buffer =
                crate::model::buffer::TextBuffer::load_from_file(&thread_path, 1 << 20, fs)
                    .unwrap();
            buffer.insert_bytes(0, b"NEW ".to_vec());
            Some(buffer.save(&thread_recovery_dir).map_err(|e| e.to_string()))
        })
        .join()
        .unwrap();
        let Some(saved) = saved else {
            eprintln!("skipping: running as root and can't drop CAP_DAC_OVERRIDE");
            return;
        };

        assert_eq!(saved, Ok(()));
        assert_eq!(std::fs::read(&link).unwrap(), b"NEW old\n");
        let leftovers: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(leftovers.len(), 2, "no temp file left: {leftovers:?}");
    }

    /// Drop the capabilities that let root ignore file permissions from the
    /// calling thread's effective set. Returns whether that worked.
    #[cfg(unix)]
    fn drop_file_access_overrides_on_this_thread() -> bool {
        #[cfg(target_os = "linux")]
        {
            #[repr(C)]
            struct CapHeader {
                version: u32,
                pid: i32,
            }
            #[repr(C)]
            #[derive(Clone, Copy, Default)]
            struct CapData {
                effective: u32,
                permitted: u32,
                inheritable: u32,
            }
            const LINUX_CAPABILITY_VERSION_3: u32 = 0x2008_0522;
            const CAP_DAC_OVERRIDE: u32 = 1;
            const CAP_DAC_READ_SEARCH: u32 = 2;
            const CAP_FOWNER: u32 = 3;
            let mut header = CapHeader {
                version: LINUX_CAPABILITY_VERSION_3,
                pid: 0,
            };
            let mut data = [CapData::default(); 2];
            // SAFETY: `header` and the two-element `data` array are what the
            // v3 capget/capset ABI reads and writes; pid 0 is this thread.
            unsafe {
                if libc::syscall(libc::SYS_capget, &mut header, data.as_mut_ptr()) != 0 {
                    return false;
                }
                data[0].effective &=
                    !(1 << CAP_DAC_OVERRIDE | 1 << CAP_DAC_READ_SEARCH | 1 << CAP_FOWNER);
                libc::syscall(libc::SYS_capset, &mut header, data.as_ptr()) == 0
            }
        }
        #[cfg(not(target_os = "linux"))]
        false
    }

    /// An owner/group the saving process can't give the new file (a group a
    /// non-root user isn't in) must not be dropped: the identity-preserving
    /// replace refuses, leaving the file as it was for the save to rewrite in
    /// place (as [`save_keeps_hard_links_together`] shows it does).
    #[cfg(unix)]
    #[test]
    fn replace_refuses_when_owner_cannot_be_set() {
        use std::os::unix::fs::MetadataExt;
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("owned.txt");
        std::fs::write(&path, b"old\n").unwrap();
        let Some((uid, gid)) = foreign_owner_for(&path) else {
            eprintln!("skipping: no second group available to test with");
            return;
        };
        std::os::unix::fs::chown(&path, Some(uid), Some(gid)).unwrap();
        let ino = std::fs::metadata(&path).unwrap().ino();

        let result =
            fs.replace_atomically(path.as_host(), b"new\n", Identity::Required, &ChownDenied);

        assert!(
            matches!(
                result,
                Err(ReplaceError::IdentityNotPreserved(
                    IdentityLoss::Attributes(_)
                ))
            ),
            "{result:?}"
        );
        let meta = std::fs::metadata(&path).unwrap();
        assert_eq!(std::fs::read(&path).unwrap(), b"old\n");
        assert_eq!(meta.ino(), ino);
        assert_eq!((meta.uid(), meta.gid()), (uid, gid));
        let names: Vec<_> = std::fs::read_dir(dir.path()).unwrap().collect();
        assert_eq!(names.len(), 1, "the temp file must not be left behind");
    }

    /// `write_file` (a best-effort replace) still replaces a file whose owner/group it can't carry
    /// over, as it always has: the editor's own files need the atomic write
    /// more than their group.
    #[cfg(unix)]
    #[test]
    fn write_file_replaces_when_owner_cannot_be_set() {
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("owned.txt");
        std::fs::write(&path, b"old\n").unwrap();
        let Some((uid, gid)) = foreign_owner_for(&path) else {
            eprintln!("skipping: no second group available to test with");
            return;
        };
        std::os::unix::fs::chown(&path, Some(uid), Some(gid)).unwrap();

        fs.replace_atomically(path.as_host(), b"new\n", Identity::BestEffort, &ChownDenied)
            .unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
    }

    /// An xattr this process may not set (e.g. a system-managed one on macOS)
    /// is dropped, and the rest still copied: giving up the atomic save for
    /// it would make most saves on such a system non-atomic.
    #[cfg(unix)]
    #[test]
    fn unsettable_xattr_keeps_the_save_atomic() {
        use std::os::unix::fs::MetadataExt;
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tagged.txt");
        std::fs::write(&path, b"old\n").unwrap();
        for name in ["user.fresh_a_system", "user.fresh_test"] {
            if let Err(e) = xattr::set(&path, name, b"kept") {
                eprintln!("skipping: user xattrs unsupported here ({e})");
                return;
            }
        }
        let ino = std::fs::metadata(&path).unwrap().ino();

        fs.replace_atomically(
            path.as_host(),
            b"new\n",
            Identity::Required,
            &XattrDenied("user.fresh_a_system"),
        )
        .unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
        assert_ne!(
            std::fs::metadata(&path).unwrap().ino(),
            ino,
            "an unsettable xattr must not force a non-atomic in-place write"
        );
        assert_eq!(
            xattr::get(&path, "user.fresh_test").unwrap().as_deref(),
            Some(&b"kept"[..])
        );
    }

    /// A save's temp file must never be more readable than the file it
    /// replaces, not even before its permissions are copied over.
    #[cfg(unix)]
    #[test]
    fn atomic_write_temp_file_is_created_with_the_original_mode() {
        use std::os::unix::fs::PermissionsExt;
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("secret.txt");

        let (temp_path, _file) = fs
            .create_temp_file_with_mode(path.as_host(), Some(0o100600))
            .unwrap();

        let mode = std::fs::metadata(temp_path.as_path())
            .unwrap()
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o600);
    }

    /// Which xattr failures merely drop that attribute: those caused by it
    /// being one the process can't set or the filesystem can't hold. Anything
    /// else still stops the atomic replace.
    #[cfg(unix)]
    #[test]
    fn xattr_errors_that_drop_only_the_attribute() {
        let drops = |code| {
            StdFileSystem::xattr_error_drops_only_the_attribute(&io::Error::from_raw_os_error(code))
        };
        assert!(drops(libc::EPERM));
        assert!(drops(libc::EACCES));
        assert!(drops(libc::ENOTSUP));
        assert!(drops(libc::EOPNOTSUPP));
        assert!(!drops(libc::ENOSPC));
        assert!(!drops(libc::EIO));
        assert!(!drops(libc::E2BIG));
    }

    /// A file capability or IMA/EVM hash/signature vouches for the old bytes
    /// and must not be carried over to new content; ordinary attributes are.
    #[cfg(unix)]
    #[test]
    fn content_bound_xattrs_are_recognized() {
        let bound = |name: &str| StdFileSystem::xattr_is_content_bound(name.as_ref());
        assert!(bound("security.capability"));
        assert!(bound("security.ima"));
        assert!(bound("security.evm"));
        assert!(!bound("security.selinux"));
        assert!(!bound("system.posix_acl_access"));
        assert!(!bound("user.xdg.origin.url"));
    }

    /// A file capability grants privileges to the executable's *content*;
    /// copying it onto whatever root just saved would hand those privileges
    /// to new code.
    #[cfg(target_os = "linux")]
    #[test]
    fn file_capability_is_not_carried_to_new_content() {
        let fs = StdFileSystem;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tool");
        std::fs::write(&path, b"old\n").unwrap();
        // VFS_CAP_REVISION_2, no flags; permitted = CAP_NET_RAW (bit 13).
        let mut cap = Vec::new();
        for word in [0x0200_0000u32, 1 << 13, 0, 0, 0] {
            cap.extend_from_slice(&word.to_le_bytes());
        }
        if let Err(e) = xattr::set(&path, "security.capability", &cap) {
            eprintln!("skipping: can't set a file capability here ({e})");
            return;
        }

        fs.write_file(path.as_host(), b"new\n").unwrap();

        assert_eq!(std::fs::read(&path).unwrap(), b"new\n");
        assert_eq!(xattr::get(&path, "security.capability").unwrap(), None);
    }

    #[test]
    fn test_write_patched_default_impl() {
        // Test that the default write_patched implementation works correctly
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let src_path = temp_dir.path().join("source.txt");
        let dst_path = temp_dir.path().join("dest.txt");

        // Create source file with known content
        fs.write_file(src_path.as_host(), b"AAABBBCCC").unwrap();

        // Apply patch: copy first 3 bytes, insert "XXX", copy last 3 bytes
        let ops = vec![
            WriteOp::Copy { offset: 0, len: 3 }, // "AAA"
            WriteOp::Insert { data: b"XXX" },    // "XXX"
            WriteOp::Copy { offset: 6, len: 3 }, // "CCC"
        ];

        fs.write_patched(src_path.as_host(), dst_path.as_host(), &ops)
            .unwrap();

        let result = fs.read_file(dst_path.as_host()).unwrap();
        assert_eq!(result, b"AAAXXXCCC");
    }

    #[test]
    fn test_write_patched_same_file() {
        // Test patching a file in-place (src == dst)
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("file.txt");

        // Create file
        fs.write_file(path.as_host(), b"Hello World").unwrap();

        // Replace "World" with "Rust"
        let ops = vec![
            WriteOp::Copy { offset: 0, len: 6 }, // "Hello "
            WriteOp::Insert { data: b"Rust" },   // "Rust"
        ];

        fs.write_patched(path.as_host(), path.as_host(), &ops)
            .unwrap();

        let result = fs.read_file(path.as_host()).unwrap();
        assert_eq!(result, b"Hello Rust");
    }

    #[test]
    fn test_write_patched_insert_only() {
        // Test a patch with only inserts (new file)
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let src_path = temp_dir.path().join("empty.txt");
        let dst_path = temp_dir.path().join("new.txt");

        // Create empty source (won't be read from)
        fs.write_file(src_path.as_host(), b"").unwrap();

        let ops = vec![WriteOp::Insert {
            data: b"All new content",
        }];

        fs.write_patched(src_path.as_host(), dst_path.as_host(), &ops)
            .unwrap();

        let result = fs.read_file(dst_path.as_host()).unwrap();
        assert_eq!(result, b"All new content");
    }

    // ====================================================================
    // search_file tests
    // ====================================================================

    fn make_search_opts(pattern_is_fixed: bool) -> FileSearchOptions {
        FileSearchOptions {
            fixed_string: pattern_is_fixed,
            case_sensitive: true,
            whole_word: false,
            max_matches: 100,
        }
    }

    #[test]
    fn test_search_file_basic() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"hello world\nfoo bar\nhello again\n")
            .unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert_eq!(matches.len(), 2);

        assert_eq!(matches[0].line, 1);
        assert_eq!(matches[0].column, 1);
        assert_eq!(matches[0].context, "hello world");

        assert_eq!(matches[1].line, 3);
        assert_eq!(matches[1].column, 1);
        assert_eq!(matches[1].context, "hello again");
    }

    #[test]
    fn test_search_file_no_matches() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"hello world\n").unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "NOTFOUND", &opts).unwrap();

        assert!(matches.is_empty());
    }

    #[test]
    fn test_search_file_case_insensitive() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"Hello HELLO hello\n")
            .unwrap();

        let opts = FileSearchOptions {
            fixed_string: true,
            case_sensitive: false,
            whole_word: false,
            max_matches: 100,
        };
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert_eq!(matches.len(), 3);
    }

    #[test]
    fn test_search_file_whole_word() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"cat concatenate catalog\n")
            .unwrap();

        let opts = FileSearchOptions {
            fixed_string: true,
            case_sensitive: true,
            whole_word: true,
            max_matches: 100,
        };
        let matches = fs.search_file(path.as_host(), "cat", &opts).unwrap();

        assert_eq!(matches.len(), 1);
        assert_eq!(matches[0].column, 1);
    }

    #[test]
    fn test_search_file_regex() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"foo123 bar456 baz\n")
            .unwrap();

        let opts = FileSearchOptions {
            fixed_string: false,
            case_sensitive: true,
            whole_word: false,
            max_matches: 100,
        };
        let matches = fs.search_file(path.as_host(), r"[a-z]+\d+", &opts).unwrap();

        assert_eq!(matches.len(), 2);
        assert_eq!(matches[0].context, "foo123 bar456 baz");
    }

    #[test]
    fn test_search_file_binary_skipped() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("binary.dat");
        let mut data = b"hello world\n".to_vec();
        data.push(0); // null byte makes it binary
        data.extend_from_slice(b"hello again\n");
        fs.write_file(path.as_host(), &data).unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert!(matches.is_empty());
    }

    /// Issue #1342 follow-up (A — extension fast-path): a file with a
    /// known-binary extension is skipped without any I/O even when its
    /// content happens to be valid UTF-8.  Previously the content
    /// heuristic was the only gate, so an ASCII `.png` would be scanned.
    #[test]
    fn test_search_file_binary_extension_skipped_despite_text_content() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("not_actually_binary.png");
        fs.write_file(path.as_host(), b"hello world\nhello again\n")
            .unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert!(
            matches.is_empty(),
            ".png extension should short-circuit before content scan"
        );
    }

    /// Issue #1342 follow-up (A — extension fast-path): the check is
    /// case-insensitive (Windows/macOS users frequently see uppercase
    /// extensions) and respects multi-segment names like `archive.tar.gz`.
    #[test]
    fn test_search_file_binary_extension_case_insensitive() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        for name in ["IMG.JPG", "archive.tar.gz", "weights.SafeTensors"] {
            let path = temp_dir.path().join(name);
            fs.write_file(path.as_host(), b"definitely text content here\n")
                .unwrap();

            let opts = make_search_opts(true);
            let matches = fs.search_file(path.as_host(), "definitely", &opts).unwrap();

            assert!(
                matches.is_empty(),
                "{} matched but extension should have skipped it",
                name
            );
        }
    }

    /// Issue #1342 follow-up (B — encoding-aware sniff): UTF-16 with BOM
    /// is recognised as text by the editor, but byte-regex search would
    /// never match a UTF-8 pattern in interleaved-NUL content.  The
    /// sniff must skip it explicitly rather than wasting I/O on regex
    /// passes that find nothing.
    #[test]
    fn test_search_file_utf16_skipped_via_encoding_gate() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("utf16.txt");
        // UTF-16 LE BOM + "hello"
        let mut data = vec![0xFF, 0xFE];
        for ch in "hello world\nhello again\n".chars() {
            let n = ch as u32;
            data.push((n & 0xFF) as u8);
            data.push(((n >> 8) & 0xFF) as u8);
        }
        fs.write_file(path.as_host(), &data).unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert!(
            matches.is_empty(),
            "UTF-16 file must be skipped: byte-regex can't match UTF-8 patterns in it"
        );
    }

    /// Issue #1342 follow-up (C — mid-stream NUL check): a file whose
    /// first 8 KB looks textual but turns binary later (self-extracting
    /// installers, mbox + attachment, log + crash dump) used to be
    /// regex-scanned end-to-end.  Once a NUL appears in any subsequent
    /// chunk, search bails out.
    #[test]
    fn test_search_file_midstream_nul_aborts_scan() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("mid.dat");

        // 9000 bytes of text — past the 8 KB header window — then a NUL,
        // then a marker the regex would otherwise find.
        let mut data = vec![b'a'; 9000];
        data.push(0);
        data.extend_from_slice(b"PATTERN_AFTER_NUL\n");
        fs.write_file(path.as_host(), &data).unwrap();

        let opts = make_search_opts(true);
        let matches = fs
            .search_file(path.as_host(), "PATTERN_AFTER_NUL", &opts)
            .unwrap();

        assert!(
            matches.is_empty(),
            "mid-stream NUL should abort scan and discard pseudo-matches"
        );
    }

    #[test]
    fn test_multiline_regex_dotall_implicit() {
        // Pattern with a literal newline + a `.+` should span the line break.
        let opts = FileSearchOptions {
            fixed_string: false,
            case_sensitive: true,
            whole_word: false,
            max_matches: 100,
        };
        let re = opts.query("foo\n.+bar").unwrap().regex;
        assert!(re.is_match(b"foo\nXXXXbar"));
        // Sanity: literal mode also matches the embedded newline.
        let opts_lit = FileSearchOptions {
            fixed_string: true,
            ..opts
        };
        let re_lit = opts_lit.query("foo\nbar").unwrap().regex;
        assert!(re_lit.is_match(b"foo\nbar"));
    }

    #[test]
    fn test_search_file_empty_file() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("empty.txt");
        fs.write_file(path.as_host(), b"").unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert!(matches.is_empty());
    }

    /// Issue #1342: Search/Replace across project locks up on huge files
    /// (multi-GB archives, model weights, audio).  Unbounded scans cap the
    /// per-file size; anything larger is treated as binary and skipped.
    #[test]
    fn test_search_file_oversized_skipped() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("oversized.txt");

        // File slightly larger than the project-search cap, with the search
        // pattern only at the very end.  Without the size guard, the scanner
        // would chew through the whole file and return a match.
        let mut data = vec![b'a'; (MAX_PROJECT_SEARCH_FILE_SIZE as usize) + 1024];
        data.extend_from_slice(b"\nUNIQUE_TAIL_MARKER\n");
        fs.write_file(path.as_host(), &data).unwrap();

        let opts = make_search_opts(true);
        let matches = fs
            .search_file(path.as_host(), "UNIQUE_TAIL_MARKER", &opts)
            .unwrap();

        assert!(matches.is_empty(), "oversized file should yield no matches");
    }

    /// Issue #1342: Some binary formats (zip-based archives like .pth, ELF
    /// tail headers, etc.) have non-null control bytes in their first 8 KB
    /// even when null bytes happen to appear later.  The unbounded scan
    /// should reject those just like the null-byte case.
    #[test]
    fn test_search_file_binary_control_char_skipped() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("ctrl.dat");
        // No null bytes, but a SUB control char (0x1A) — same byte that
        // identifies PNG headers and many other binary formats.
        let mut data = b"hello world\n".to_vec();
        data.push(0x1A);
        data.extend_from_slice(b"hello again\n");
        fs.write_file(path.as_host(), &data).unwrap();

        let opts = make_search_opts(true);
        let matches = fs.search_file(path.as_host(), "hello", &opts).unwrap();

        assert!(matches.is_empty());
    }

    #[test]
    fn test_search_file_max_matches() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("test.txt");
        fs.write_file(path.as_host(), b"aa bb aa cc aa dd aa\n")
            .unwrap();

        let opts = FileSearchOptions {
            fixed_string: true,
            case_sensitive: true,
            whole_word: false,
            max_matches: 2,
        };
        let matches = fs.search_file(path.as_host(), "aa", &opts).unwrap();

        assert_eq!(matches.len(), 2);
    }

    #[test]
    fn test_search_file_larger_than_a_window() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("large.txt");

        // A file larger than a 1 MB search window
        let mut content = Vec::new();
        for i in 0..100_000 {
            content.extend_from_slice(format!("line {} content here\n", i).as_bytes());
        }
        fs.write_file(path.as_host(), &content).unwrap();

        let opts = FileSearchOptions {
            fixed_string: true,
            case_sensitive: true,
            whole_word: false,
            max_matches: 1000,
        };
        let all_matches = fs.search_file(path.as_host(), "line 5000", &opts).unwrap();

        // "line 5000" matches: "line 5000 ", "line 50000 "..  "line 50009 "
        // = 11 matches (5000, 50000-50009)
        assert_eq!(all_matches.len(), 11);

        // Verify line numbers are correct
        let first = &all_matches[0];
        assert_eq!(first.line, 5001); // 0-indexed lines, 1-based line numbers
        assert_eq!(first.column, 1);
        assert!(first.context.starts_with("line 5000"));
    }

    #[test]
    fn test_search_file_no_duplicates_across_windows() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("large.txt");

        // Create file with matches near chunk boundaries
        let mut content = Vec::new();
        for i in 0..100_000 {
            content.extend_from_slice(format!("MARKER_{:06}\n", i).as_bytes());
        }
        fs.write_file(path.as_host(), &content).unwrap();

        let opts = FileSearchOptions {
            fixed_string: true,
            case_sensitive: true,
            whole_word: false,
            max_matches: 200_000,
        };
        // The file is over 1MB, so the search crosses window boundaries.
        let all_matches = fs.search_file(path.as_host(), "MARKER_", &opts).unwrap();

        // Exactly one match per line, no duplicates
        assert_eq!(all_matches.len(), 100_000);
        // Check no duplicate byte offsets
        let mut offsets: Vec<usize> = all_matches.iter().map(|m| m.byte_offset).collect();
        offsets.sort();
        offsets.dedup();
        assert_eq!(offsets.len(), 100_000);
    }

    #[test]
    fn test_search_file_line_numbers_across_chunks() {
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("large.txt");

        // Create file where we know exact line numbers
        let mut content = Vec::new();
        let total_lines = 100_000;
        for i in 0..total_lines {
            if i == 99_999 {
                content.extend_from_slice(b"FINDME at the end\n");
            } else {
                content.extend_from_slice(format!("padding line {}\n", i).as_bytes());
            }
        }
        fs.write_file(path.as_host(), &content).unwrap();

        let opts = make_search_opts(true);
        let all_matches = fs.search_file(path.as_host(), "FINDME", &opts).unwrap();

        assert_eq!(all_matches.len(), 1);
        assert_eq!(all_matches[0].line, total_lines); // last line
        assert_eq!(all_matches[0].context, "FINDME at the end");
    }

    // ====================================================================
    // walk_files tests
    // ====================================================================

    /// Helper: create a directory tree for walk_files tests.
    /// Returns the tempdir (must be kept alive for the duration of the test).
    fn make_walk_tree() -> tempfile::TempDir {
        let fs = StdFileSystem;
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();

        // root/
        //   a.txt
        //   b.txt
        //   sub/
        //     c.txt
        //     deep/
        //       d.txt
        //   .hidden_dir/
        //     secret.txt
        //   .hidden_file
        //   node_modules/
        //     pkg.json
        //   target/
        //     debug.o
        fs.write_file(root.join("a.txt").as_host(), b"a").unwrap();
        fs.write_file(root.join("b.txt").as_host(), b"b").unwrap();
        fs.create_dir_all(root.join("sub/deep").as_host()).unwrap();
        fs.write_file(root.join("sub/c.txt").as_host(), b"c")
            .unwrap();
        fs.write_file(root.join("sub/deep/d.txt").as_host(), b"d")
            .unwrap();
        fs.create_dir_all(root.join(".hidden_dir").as_host())
            .unwrap();
        fs.write_file(root.join(".hidden_dir/secret.txt").as_host(), b"s")
            .unwrap();
        fs.write_file(root.join(".hidden_file").as_host(), b"h")
            .unwrap();
        fs.create_dir_all(root.join("node_modules").as_host())
            .unwrap();
        fs.write_file(root.join("node_modules/pkg.json").as_host(), b"{}")
            .unwrap();
        fs.create_dir_all(root.join("target").as_host()).unwrap();
        fs.write_file(root.join("target/debug.o").as_host(), b"elf")
            .unwrap();

        tmp
    }

    #[test]
    fn test_walk_files_std_basic() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(
            tmp.path().as_host(),
            &["node_modules", "target"],
            &cancel,
            &mut |_path, rel| {
                found.push(rel.to_string());
                true
            },
        )
        .unwrap();

        found.sort();
        assert_eq!(found, vec!["a.txt", "b.txt", "sub/c.txt", "sub/deep/d.txt"]);
    }

    /// A `\` is an ordinary character in a Unix file name, so the walk has to
    /// report it verbatim. It used to rewrite every `\` in the relative path
    /// to `/`, which renamed the file to one that does not exist and made the
    /// walk disagree with `read_dir` about it.
    #[cfg(not(windows))]
    #[test]
    fn test_walk_files_std_keeps_a_backslash_in_a_name() {
        let tmp = tempfile::TempDir::new().unwrap();
        std::fs::write(tmp.path().join("a\\b.txt"), "x").unwrap();
        std::fs::create_dir(tmp.path().join("sub")).unwrap();
        std::fs::write(tmp.path().join("sub").join("c\\d.txt"), "x").unwrap();

        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();
        fs.walk_files(tmp.path().as_host(), &[], &cancel, &mut |_path, rel| {
            found.push(rel.to_string());
            true
        })
        .unwrap();

        found.sort();
        assert_eq!(found, vec!["a\\b.txt", "sub/c\\d.txt"]);
    }

    /// The walk and `read_dir` are two answers to "what is in this directory",
    /// and the file finder reads both — the prefix probe through `read_dir`,
    /// the cached project list through the walk. They have to name a file the
    /// same way or a consumer comparing their output sees one file as two.
    #[cfg(not(windows))]
    #[test]
    fn test_walk_and_read_dir_agree_on_awkward_names() {
        let tmp = tempfile::TempDir::new().unwrap();
        let names = [
            "a\\b.txt",
            "plain.txt",
            "two words.txt",
            "sem:icolon.txt",
            "caf\u{e9}.txt",
            "e\u{301}combining.txt",
        ];
        for name in names {
            std::fs::write(tmp.path().join(name), "x").unwrap();
        }

        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut walked: Vec<String> = Vec::new();
        fs.walk_files(tmp.path().as_host(), &[], &cancel, &mut |_path, rel| {
            walked.push(rel.to_string());
            true
        })
        .unwrap();

        let mut listed: Vec<String> = fs
            .read_dir(tmp.path().as_host())
            .unwrap()
            .into_iter()
            .filter(|e| e.is_file())
            .map(|e| e.name)
            .collect();

        walked.sort();
        listed.sort();
        assert_eq!(walked, listed);
    }

    #[test]
    fn test_walk_files_std_skips_hidden() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(tmp.path().as_host(), &[], &cancel, &mut |_path, rel| {
            found.push(rel.to_string());
            true
        })
        .unwrap();

        // Hidden files/dirs should be excluded, but node_modules and target
        // are NOT skipped (empty skip list)
        assert!(!found.iter().any(|f| f.contains(".hidden")));
        assert!(found.iter().any(|f| f.contains("node_modules")));
        assert!(found.iter().any(|f| f.contains("target")));
    }

    #[test]
    fn test_walk_files_std_skip_dirs() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(
            tmp.path().as_host(),
            &["node_modules", "target", "deep"],
            &cancel,
            &mut |_path, rel| {
                found.push(rel.to_string());
                true
            },
        )
        .unwrap();

        found.sort();
        // "deep" dir is also skipped, so d.txt should not appear
        assert_eq!(found, vec!["a.txt", "b.txt", "sub/c.txt"]);
    }

    #[test]
    fn test_walk_files_std_cancel() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(
            tmp.path().as_host(),
            &["node_modules", "target"],
            &cancel,
            &mut |_path, rel| {
                found.push(rel.to_string());
                // Cancel after finding the first file
                cancel.store(true, std::sync::atomic::Ordering::Relaxed);
                true
            },
        )
        .unwrap();

        assert_eq!(found.len(), 1, "Should stop after cancel is set");
    }

    #[test]
    fn test_walk_files_std_on_file_returns_false() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut count = 0usize;

        fs.walk_files(
            tmp.path().as_host(),
            &["node_modules", "target"],
            &cancel,
            &mut |_path, _rel| {
                count += 1;
                count < 2 // stop after 2 files
            },
        )
        .unwrap();

        assert_eq!(count, 2, "Should stop when on_file returns false");
    }

    #[test]
    fn test_walk_files_std_empty_dir() {
        let tmp = tempfile::tempdir().unwrap();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(tmp.path().as_host(), &[], &cancel, &mut |_path, rel| {
            found.push(rel.to_string());
            true
        })
        .unwrap();

        assert!(found.is_empty());
    }

    #[test]
    fn test_walk_files_std_nonexistent_root() {
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        // Non-existent root should not panic, just return Ok with no files
        let result = fs.walk_files(
            Path::new("/nonexistent/path/that/does/not/exist").as_host(),
            &[],
            &cancel,
            &mut |_path, rel| {
                found.push(rel.to_string());
                true
            },
        );

        assert!(result.is_ok());
        assert!(found.is_empty());
    }

    /// Collect `(rel, is_dir)` from a walk of `make_walk_tree` under `opts`.
    fn walk_rels(opts: &WalkOptions<'_>) -> Vec<(String, bool)> {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut seen = Vec::new();
        fs.walk(tmp.path().as_host(), opts, &cancel, &mut |entry| {
            seen.push((
                entry.rel.to_string(),
                entry.entry_type == EntryType::Directory,
            ));
            true
        })
        .expect("walk");
        seen.sort();
        seen
    }

    #[test]
    fn include_hidden_is_what_makes_a_dotfile_store_visible() {
        let hidden: Vec<_> = walk_rels(&WalkOptions {
            include_hidden: true,
            ..WalkOptions::default()
        })
        .into_iter()
        .map(|(rel, _)| rel)
        .collect();
        assert!(hidden.iter().any(|rel| rel == ".hidden_file"), "{hidden:?}");
        assert!(
            hidden.iter().any(|rel| rel == ".hidden_dir/secret.txt"),
            "{hidden:?}"
        );

        let visible: Vec<_> = walk_rels(&WalkOptions::default())
            .into_iter()
            .map(|(rel, _)| rel)
            .collect();
        assert!(
            !visible.iter().any(|rel| rel.starts_with('.')),
            "{visible:?}"
        );
    }

    #[test]
    fn include_dirs_decides_whether_directories_are_reported() {
        let with_dirs = walk_rels(&WalkOptions {
            include_dirs: true,
            ..WalkOptions::default()
        });
        assert!(
            with_dirs
                .iter()
                .any(|(rel, is_dir)| rel == "sub" && *is_dir),
            "{with_dirs:?}"
        );

        let without = walk_rels(&WalkOptions::default());
        assert!(
            without.iter().all(|(_, is_dir)| !*is_dir),
            "files only: {without:?}"
        );
    }

    #[test]
    fn max_depth_bounds_how_far_below_the_root_a_walk_goes() {
        let shallow: Vec<_> = walk_rels(&WalkOptions {
            max_depth: 1,
            ..WalkOptions::default()
        })
        .into_iter()
        .map(|(rel, _)| rel)
        .collect();
        assert!(shallow.contains(&"a.txt".to_string()), "{shallow:?}");
        assert!(
            !shallow.iter().any(|rel| rel.contains('/')),
            "nothing below the first level: {shallow:?}"
        );

        let deeper: Vec<_> = walk_rels(&WalkOptions {
            max_depth: 2,
            ..WalkOptions::default()
        })
        .into_iter()
        .map(|(rel, _)| rel)
        .collect();
        assert!(deeper.contains(&"sub/c.txt".to_string()), "{deeper:?}");
        assert!(
            !deeper.contains(&"sub/deep/d.txt".to_string()),
            "still bounded: {deeper:?}"
        );
    }

    #[test]
    fn max_entries_stops_the_walk() {
        let capped = walk_rels(&WalkOptions {
            max_entries: 2,
            ..WalkOptions::default()
        });
        assert_eq!(capped.len(), 2, "{capped:?}");
    }

    #[test]
    fn walk_files_is_not_capped_by_the_default_entry_limit() {
        // Project search and grep rely on `walk_files` having no cap.
        assert_eq!(
            WalkOptions::default().max_entries,
            50_000,
            "the default is capped on purpose"
        );
        assert_eq!(
            walk_files_options(&[]).max_entries,
            usize::MAX,
            "and walk_files must not inherit that cap"
        );
    }

    #[test]
    fn a_walked_entry_carries_the_metadata_the_caller_was_promised() {
        let tmp = tempfile::tempdir().unwrap();
        let fs = StdFileSystem;
        fs.write_file(tmp.path().join("sized.txt").as_host(), b"1234567890")
            .unwrap();

        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut size = None;
        let mut modified = None;
        fs.walk(
            tmp.path().as_host(),
            &WalkOptions::default(),
            &cancel,
            &mut |entry| {
                size = Some(entry.metadata.size);
                modified = entry.metadata.modified;
                true
            },
        )
        .expect("walk");

        assert_eq!(
            size,
            Some(10),
            "size comes from the walk, not a second stat"
        );
        assert!(modified.is_some(), "and so does the mtime");
    }

    #[test]
    fn a_walk_of_a_missing_root_is_empty_rather_than_an_error() {
        // Callers depend on a missing root being an empty walk, not an error.
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut seen = 0usize;

        let result = fs.walk(
            Path::new("/nonexistent/path/that/does/not/exist").as_host(),
            &WalkOptions {
                skip_dirs: &[],
                include_hidden: true,
                include_dirs: true,
                max_depth: usize::MAX,
                max_entries: usize::MAX,
            },
            &cancel,
            &mut |_entry| {
                seen += 1;
                true
            },
        );

        assert!(
            result.is_ok(),
            "a missing root is an empty walk, not an error"
        );
        assert_eq!(seen, 0);
    }

    #[test]
    fn test_walk_files_std_relative_paths_use_forward_slashes() {
        let tmp = make_walk_tree();
        let fs = StdFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);
        let mut found: Vec<String> = Vec::new();

        fs.walk_files(
            tmp.path().as_host(),
            &["node_modules", "target"],
            &cancel,
            &mut |_path, rel| {
                found.push(rel.to_string());
                true
            },
        )
        .unwrap();

        // All paths should use forward slashes (even on Windows)
        for path in &found {
            assert!(!path.contains('\\'), "Path should use / not \\: {}", path);
        }
    }

    #[test]
    fn test_walk_files_noop_returns_error() {
        let fs = NoopFileSystem;
        let cancel = std::sync::atomic::AtomicBool::new(false);

        let result = fs.walk_files(
            Path::new("/noop/path").as_host(),
            &[],
            &cancel,
            &mut |_path, _rel| true,
        );

        assert!(result.is_err());
        assert_eq!(result.unwrap_err().kind(), std::io::ErrorKind::Unsupported);
    }

    /// `is_writable()` must agree with the kernel's `faccessat(W_OK, AT_EACCESS)`
    /// on a regular, writable file owned by the current user. This pins down the
    /// contract that we delegate writability to the kernel — which is what makes
    /// the fix for #1765 (POSIX ACLs ignored) correct: the kernel honours ACLs,
    /// capabilities, and read-only mounts, while a manual mode-bit walk does not.
    #[test]
    #[cfg(unix)]
    fn test_is_writable_matches_kernel_for_owner_writable() {
        use std::os::unix::ffi::OsStrExt;
        let fs = StdFileSystem;
        let temp_dir = tempfile::tempdir().unwrap();
        let path = temp_dir.path().join("writable.txt");
        fs.write_file(path.as_host(), b"x").unwrap();
        fs.set_permissions(path.as_host(), &FilePermissions::from_mode(0o600))
            .unwrap();

        let c_path = std::ffi::CString::new(path.as_os_str().as_bytes()).unwrap();
        let kernel_writable = unsafe {
            libc::faccessat(
                libc::AT_FDCWD,
                c_path.as_ptr(),
                libc::W_OK,
                libc::AT_EACCESS,
            )
        } == 0;
        assert!(
            kernel_writable,
            "owner-writable file must be writable per kernel"
        );
        assert_eq!(fs.is_writable(path.as_host()), kernel_writable);
    }

    /// Regression test for #1765: a POSIX ACL granting write access to the
    /// effective user must be honoured by `is_writable`, even when the inode's
    /// "other" mode bits would say the file is read-only.
    ///
    /// The setup needs three things that aren't available in vanilla CI:
    ///   * `setfacl` (acl userspace)
    ///   * the ability to chown the test file to a foreign uid (root)
    ///   * a non-root uid the test child can switch to (we use `nobody`, 65534)
    ///
    /// On Linux test runners that have all three, this exercises the exact
    /// scenario from the bug report: a file owned by uid 999, mode 0o600,
    /// with a named-user ACL granting our user rw — fixed code reports the
    /// file writable, the previous mode-bits-only code reported it read-only.
    ///
    /// Run manually with:
    ///   sudo cargo test -p fresh-editor --features runtime \
    ///       test_is_writable_respects_posix_acl -- --ignored --nocapture
    #[test]
    #[ignore = "requires root + setfacl; see test docstring"]
    #[cfg(target_os = "linux")]
    fn test_is_writable_respects_posix_acl() {
        use std::os::unix::ffi::OsStrExt;
        use std::process::Command;

        // SAFETY: geteuid is always safe.
        if unsafe { libc::geteuid() } != 0 {
            panic!("test must be run as root (need to chown to a foreign uid)");
        }
        let setfacl_ok = Command::new("setfacl").arg("--version").output().is_ok();
        assert!(setfacl_ok, "setfacl must be installed");

        // The non-root uid we drop to in the child. 65534 is the conventional
        // "nobody" uid on Linux.
        let test_uid: libc::uid_t = 65534;
        let test_gid: libc::gid_t = 65534;
        // A different "foreign" uid for the file's owner so the test user
        // is neither owner nor a group member — i.e. matches against the
        // "other" mode bits, which are 0 here.
        let foreign_uid: libc::uid_t = 9999;
        let foreign_gid: libc::gid_t = 9999;

        let temp_dir = tempfile::tempdir().unwrap();
        // Ensure the child can traverse into the test dir.
        std::fs::set_permissions(
            temp_dir.path(),
            <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o755),
        )
        .unwrap();

        let file = temp_dir.path().join("acl_test.txt");
        std::fs::write(&file, b"hi").unwrap();

        let c_file = std::ffi::CString::new(file.as_os_str().as_bytes()).unwrap();
        // SAFETY: c_file is a NUL-terminated path; the uids/gids are valid.
        let r = unsafe { libc::chown(c_file.as_ptr(), foreign_uid, foreign_gid) };
        assert_eq!(r, 0, "chown failed: {}", io::Error::last_os_error());
        std::fs::set_permissions(
            &file,
            <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o600),
        )
        .unwrap();

        let acl_status = Command::new("setfacl")
            .args(["-m", &format!("u:{test_uid}:rw")])
            .arg(&file)
            .status()
            .unwrap();
        assert!(
            acl_status.success(),
            "setfacl failed (does the filesystem support ACLs?)",
        );

        // Fork + setuid in the child. Keep the child's work to bare syscalls
        // and exit via _exit (skipping atexit handlers) to stay safe in a
        // multi-threaded test runner.
        // SAFETY: fork is allowed, but the child must avoid touching shared
        // mutable state. We only call setgid/setuid + a single metadata read,
        // then _exit.
        let pid = unsafe { libc::fork() };
        if pid < 0 {
            panic!("fork failed: {}", io::Error::last_os_error());
        }
        if pid == 0 {
            // Child
            // SAFETY: setgid/setuid are async-signal-safe.
            if unsafe { libc::setgid(test_gid) } != 0 {
                unsafe { libc::_exit(2) };
            }
            if unsafe { libc::setuid(test_uid) } != 0 {
                unsafe { libc::_exit(3) };
            }
            let writable = StdFileSystem.is_writable(file.as_host());
            unsafe { libc::_exit(if writable { 0 } else { 1 }) };
        }

        // Parent
        let mut status: libc::c_int = 0;
        // SAFETY: pid is a valid child; status is a writable c_int.
        let r = unsafe { libc::waitpid(pid, &mut status, 0) };
        assert!(r > 0, "waitpid failed: {}", io::Error::last_os_error());
        let exited_normally = (status & 0x7f) == 0;
        let exit_code = (status >> 8) & 0xff;
        assert!(
            exited_normally,
            "child terminated abnormally; status={status}"
        );
        assert_eq!(
            exit_code, 0,
            "child reported file NOT writable (exit_code={exit_code}); ACL was ignored",
        );
    }

    // ── `~` is expanded against the filesystem's own home ───────────────

    /// The case the old `expand_tilde` could not get right: the home is the
    /// *host's*, and the join follows the host's rules, not the client's.
    #[test]
    fn a_tilde_expands_against_a_posix_home_with_posix_rules() {
        let home = HostPath::from_os_str(std::ffi::OsStr::new("/home/user"));
        let under = |s| expand_tilde_under(PathStyle::Posix, Some(home), s);
        assert_eq!(
            under("~/notes.txt").as_host_path(),
            home.under(PathStyle::Posix)
                .join_rel("notes.txt")
                .as_host_path()
        );
        assert_eq!(under("~").as_host_path(), home);
        assert_eq!(under("~/").as_host_path(), home);
        assert_eq!(
            under("~/src/main.rs").to_wire_string(),
            "/home/user/src/main.rs",
            "joined with the host's separator, so the host has this file"
        );
    }

    #[test]
    fn a_tilde_expands_against_a_windows_home_with_windows_rules() {
        let home = HostPath::from_os_str(std::ffi::OsStr::new(r"C:\Users\me"));
        let under = |s| expand_tilde_under(PathStyle::Windows, Some(home), s);
        assert_eq!(
            under(r"~\notes.txt").to_wire_string(),
            r"C:\Users\me\notes.txt"
        );
        assert_eq!(
            under("~/notes.txt").to_wire_string(),
            r"C:\Users\me\notes.txt",
            "a Windows host accepts either separator from the user"
        );
        assert_eq!(under("~").as_host_path(), home);
    }

    #[test]
    fn a_path_with_no_tilde_is_left_exactly_as_typed() {
        let home = HostPath::from_os_str(std::ffi::OsStr::new("/home/user"));
        for input in ["/absolute/path", "relative/path", ""] {
            assert_eq!(
                expand_tilde_under(PathStyle::Posix, Some(home), input).to_wire_string(),
                input
            );
        }
    }

    /// `~bob` is another user's home. The filesystem has not been asked where
    /// that is, and the old code answered `<my home>/bob` — a different
    /// directory, silently.
    #[test]
    fn another_users_home_is_not_expanded() {
        let home = HostPath::from_os_str(std::ffi::OsStr::new("/home/user"));
        assert_eq!(
            expand_tilde_under(PathStyle::Posix, Some(home), "~bob/notes.txt").to_wire_string(),
            "~bob/notes.txt"
        );
        // On a POSIX host a `\` is part of the name, so `~\x` is not
        // `<home>/x` either — it is a relative file literally called `~\x`.
        assert_eq!(
            expand_tilde_under(PathStyle::Posix, Some(home), r"~\x").to_wire_string(),
            r"~\x"
        );
    }

    #[test]
    fn with_no_home_to_offer_the_tilde_is_left_in_place() {
        assert_eq!(
            expand_tilde_under(PathStyle::Posix, None, "~/notes.txt").to_wire_string(),
            "~/notes.txt"
        );
    }

    /// Temp names made for a file carry only the start of its name, so they
    /// stay within the name limit of filesystems that allow short names
    /// (eCryptfs: ~143 bytes) even for a file whose name is near the usual
    /// 255-byte limit (issue #3409), and are still recognised as temp names.
    #[test]
    fn temp_names_for_long_file_names_stay_short() {
        for long in ["n".repeat(250), "é".repeat(125)] {
            assert_eq!(long.len(), 250);
            let path = Path::new("/some/dir").join(&long);

            let style = PathStyle::host();
            let sibling = sibling_temp_path(path.as_host().under(style));
            let name = sibling.under(style).file_name().unwrap().to_str().unwrap();
            assert!(
                name.len() <= MAX_TEMP_NAME_BYTES,
                "{} bytes: {name}",
                name.len()
            );
            assert_eq!(
                sibling.under(style).parent(),
                path.as_host().under(style).parent()
            );
            assert_eq!(sibling_temp_pid(name), Some(std::process::id()));

            let unique = StdFileSystem.unique_temp_path(path.as_host());
            let name = unique.under(style).file_name().unwrap().to_str().unwrap();
            assert!(name.len() <= MAX_TEMP_NAME_BYTES, "{name}");
        }
        // A short name is kept whole.
        assert_eq!(
            temp_name_stem(Path::new("/d/notes.txt").as_host().under(PathStyle::Posix)),
            "notes.txt"
        );
    }

    /// A local filesystem that counts whole-file reads.
    struct ReadCountingFs {
        read_file_calls: std::sync::atomic::AtomicUsize,
    }

    impl FileSystem for ReadCountingFs {
        fn style(&self) -> PathStyle {
            PathStyle::host()
        }

        fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
            let path = path.as_path();
            self.read_file_calls
                .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            StdFileSystem.read_file(path.as_host())
        }
        fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
            let path = path.as_path();
            StdFileSystem.read_range(path.as_host(), offset, len)
        }
        fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.write_file(path.as_host(), data)
        }
        fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            StdFileSystem.create_file(path.as_host())
        }
        fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            StdFileSystem.create_new_file(path.as_host())
        }
        fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            StdFileSystem.create_new_private_file(path.as_host())
        }
        fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
            let path = path.as_path();
            StdFileSystem.open_file(path.as_host())
        }
        fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            StdFileSystem.open_file_for_write(path.as_host())
        }
        fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            StdFileSystem.open_file_for_append(path.as_host())
        }
        fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.set_file_length(path.as_host(), len)
        }
        fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
            let from = from.as_path();
            let to = to.as_path();
            StdFileSystem.rename(from.as_host(), to.as_host())
        }
        fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
            let from = from.as_path();
            let to = to.as_path();
            StdFileSystem.copy(from.as_host(), to.as_host())
        }
        fn remove_file(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.remove_file(path.as_host())
        }
        fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.remove_dir(path.as_host())
        }
        fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            let path = path.as_path();
            StdFileSystem.metadata(path.as_host())
        }
        fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            let path = path.as_path();
            StdFileSystem.symlink_metadata(path.as_host())
        }
        fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
            let path = path.as_path();
            StdFileSystem.is_dir(path.as_host())
        }
        fn is_file(&self, path: &HostPath) -> io::Result<bool> {
            let path = path.as_path();
            StdFileSystem.is_file(path.as_host())
        }
        fn set_permissions(
            &self,
            path: &HostPath,
            permissions: &FilePermissions,
        ) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.set_permissions(path.as_host(), permissions)
        }
        fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
            let path = path.as_path();
            StdFileSystem.read_dir(path.as_host())
        }
        fn create_dir(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.create_dir(path.as_host())
        }
        fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.create_dir_all(path.as_host())
        }
        fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
            let path = path.as_path();
            StdFileSystem.canonicalize(path.as_host())
        }
        fn current_uid(&self) -> u32 {
            StdFileSystem.current_uid()
        }
        fn sudo_write(
            &self,
            path: &HostPath,
            data: &[u8],
            mode: Option<u32>,
            owner: Option<(u32, u32)>,
        ) -> io::Result<()> {
            let path = path.as_path();
            StdFileSystem.sudo_write(path.as_host(), data, mode, owner)
        }
        fn search_file(
            &self,
            path: &HostPath,
            pattern: &str,
            opts: &FileSearchOptions,
        ) -> io::Result<Vec<SearchMatch>> {
            default_search_file(&StdFileSystem, path, pattern, opts)
        }
        fn walk(
            &self,
            root: &HostPath,
            opts: &WalkOptions<'_>,
            cancel: &std::sync::atomic::AtomicBool,
            on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
        ) -> io::Result<()> {
            let root = root.as_path();
            StdFileSystem.walk(root.as_host(), opts, cancel, on_entry)
        }
    }

    /// The default `content_digest` is the file's size and SHA-256, got by
    /// streaming it rather than reading it whole.
    #[test]
    fn default_content_digest_streams_the_files_sha256() {
        use sha2::{Digest, Sha256};
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("big.bin");
        // Several chunks and a partial one.
        let content: Vec<u8> = (0..CONTENT_DIGEST_CHUNK * 3 + 17)
            .map(|i| (i % 251) as u8)
            .collect();
        std::fs::write(&path, &content).unwrap();
        let fs = ReadCountingFs {
            read_file_calls: Default::default(),
        };

        let digest = fs.content_digest(path.as_host()).unwrap();

        let expected: [u8; 32] = Sha256::digest(&content).into();
        assert_eq!(digest.size, content.len() as u64);
        assert_eq!(digest.sha256, expected);
        assert_eq!(digest, ContentDigest::of(&content));
        assert_eq!(
            fs.read_file_calls.load(std::sync::atomic::Ordering::SeqCst),
            0
        );
    }

    /// Chunks digest as their concatenation does, so a save that writes a
    /// file in pieces compares equal to the file hashed whole.
    #[test]
    fn content_digest_of_chunks_is_that_of_their_concatenation() {
        assert_eq!(
            ContentDigest::of_chunks([&b"first "[..], b"", b"original\n"]),
            ContentDigest::of(b"first original\n")
        );
        assert_ne!(
            ContentDigest::of(b"first original\n"),
            ContentDigest::of(b"FIRST ORIGINAL\n")
        );
    }

    /// A missing file is an error, not the digest of nothing.
    #[test]
    fn content_digest_of_a_missing_file_is_not_found() {
        let dir = tempfile::tempdir().unwrap();
        let err = StdFileSystem
            .content_digest(dir.path().join("missing").as_host())
            .unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::NotFound);
    }
}
