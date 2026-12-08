//! The editor's [`FileSystem`] as one request (`fs.call`): each of the
//! trait's methods is a [`Call`] carrying its arguments, answered by the
//! workspace's own filesystem on the server (`host/fs_calls.rs`) with an
//! [`Outcome`]. An editor attached to a server in another process reaches
//! its files this way (`editor_fs.rs`), so every operation has one
//! implementation: the workspace's (`StdFileSystem` for a folder on the
//! server's machine, the SSH agent's for one on a remote host).
//!
//! A file opened for reading or writing, and a walk, stay open on the
//! server as a handle the calls after it name, closed by [`Call::Close`]
//! or when the client goes.

use base64::Engine;
use serde::{Deserialize, Serialize};

use super::TS;

use crate::model::filesystem::{
    ContentDigest, DirEntry, EntryType, FileMetadata, FilePermissions, FileSearchOptions,
    IdentityLoss, ReplaceError, SearchMatch,
};
use crate::model::host_path::{HostPathBuf, PathStyle};

/// Bytes, base64 on the wire.
#[derive(Debug, Clone, Default, PartialEq, Eq, TS)]
#[ts(type = "string")]
pub struct Bytes(pub Vec<u8>);

impl Serialize for Bytes {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&base64::engine::general_purpose::STANDARD.encode(&self.0))
    }
}

impl<'de> Deserialize<'de> for Bytes {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let s = String::deserialize(d)?;
        base64::engine::general_purpose::STANDARD
            .decode(s)
            .map(Bytes)
            .map_err(serde::de::Error::custom)
    }
}

/// One step of [`Call::WritePatched`]: `WriteOp`, owning its bytes.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
pub enum Patch {
    Copy { offset: u64, len: u64 },
    Insert { data: Bytes },
}

/// `WalkOptions`, owning its names.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WalkOpts {
    pub skip_dirs: Vec<String>,
    pub include_hidden: bool,
    pub include_dirs: bool,
    pub max_depth: usize,
    pub max_entries: usize,
}

/// One entry a walk reported: `WalkEntry`, owning its path.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Walked {
    pub path: HostPathBuf,
    pub rel: String,
    pub entry_type: EntryType,
    pub metadata: FileMetadata,
}

/// Where [`Call::Seek`] moves a reader: `std::io::SeekFrom`.
#[derive(Debug, Clone, Copy, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
pub enum SeekTo {
    Start(u64),
    End(i64),
    Current(i64),
}

impl From<SeekTo> for std::io::SeekFrom {
    fn from(s: SeekTo) -> Self {
        match s {
            SeekTo::Start(n) => std::io::SeekFrom::Start(n),
            SeekTo::End(n) => std::io::SeekFrom::End(n),
            SeekTo::Current(n) => std::io::SeekFrom::Current(n),
        }
    }
}

impl From<std::io::SeekFrom> for SeekTo {
    fn from(s: std::io::SeekFrom) -> Self {
        match s {
            std::io::SeekFrom::Start(n) => SeekTo::Start(n),
            std::io::SeekFrom::End(n) => SeekTo::End(n),
            std::io::SeekFrom::Current(n) => SeekTo::Current(n),
        }
    }
}

/// A call of the workspace's `FileSystem`: its method (`method`, the
/// trait's name for it) and arguments. The methods the trait provides on
/// top of these (`at`, `metadata_if_exists`, `temp_path_for`,
/// `expand_tilde`, `resolve_typed_path`, `walk_files`) are the client's,
/// made of these calls; the connection's own (`remote_*`) are the client's.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(tag = "method", rename_all = "snake_case")]
pub enum Call {
    Style,
    ReadFile {
        path: HostPathBuf,
    },
    ReadRange {
        path: HostPathBuf,
        offset: u64,
        len: usize,
    },
    CountLineFeedsInRange {
        path: HostPathBuf,
        offset: u64,
        len: usize,
    },
    ContentDigest {
        path: HostPathBuf,
    },
    WriteFile {
        path: HostPathBuf,
        data: Bytes,
    },
    ReplaceFilePreservingIdentity {
        path: HostPathBuf,
        data: Bytes,
    },
    /// Opens a writer: answers its handle.
    CreateFile {
        path: HostPathBuf,
    },
    /// Opens a writer: answers its handle.
    CreateNewFile {
        path: HostPathBuf,
    },
    /// Opens a writer: answers its handle.
    CreateNewPrivateFile {
        path: HostPathBuf,
    },
    /// Opens a reader: answers its handle.
    OpenFile {
        path: HostPathBuf,
    },
    /// Opens a writer: answers its handle.
    OpenFileForWrite {
        path: HostPathBuf,
    },
    /// Opens a writer: answers its handle.
    OpenFileForAppend {
        path: HostPathBuf,
    },
    SetFileLength {
        path: HostPathBuf,
        len: u64,
    },
    WritePatched {
        src: HostPathBuf,
        dst: HostPathBuf,
        ops: Vec<Patch>,
    },
    Rename {
        from: HostPathBuf,
        to: HostPathBuf,
    },
    Copy {
        from: HostPathBuf,
        to: HostPathBuf,
    },
    RemoveFile {
        path: HostPathBuf,
    },
    RemoveDir {
        path: HostPathBuf,
    },
    CopyDirAll {
        src: HostPathBuf,
        dst: HostPathBuf,
    },
    Metadata {
        path: HostPathBuf,
    },
    SymlinkMetadata {
        path: HostPathBuf,
    },
    Exists {
        path: HostPathBuf,
    },
    IsDir {
        path: HostPathBuf,
    },
    IsFile {
        path: HostPathBuf,
    },
    IsWritable {
        path: HostPathBuf,
    },
    SetPermissions {
        path: HostPathBuf,
        permissions: FilePermissions,
    },
    ReadDir {
        path: HostPathBuf,
    },
    CreateDir {
        path: HostPathBuf,
    },
    CreateDirAll {
        path: HostPathBuf,
    },
    Canonicalize {
        path: HostPathBuf,
    },
    CurrentUid,
    IsOwner {
        path: HostPathBuf,
    },
    UniqueTempPath {
        dest: HostPathBuf,
    },
    HomeDir,
    SearchFile {
        path: HostPathBuf,
        pattern: String,
        opts: FileSearchOptions,
    },
    /// Runs `sudo` on the host: a program, so only in a trusted workspace.
    SudoWrite {
        path: HostPathBuf,
        data: Bytes,
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    },
    FindUp {
        start: HostPathBuf,
        markers: Vec<String>,
        max_dirs: Option<usize>,
    },
    /// Starts a walk: answers its handle, whose entries
    /// [`Call::WalkNext`] takes.
    Walk {
        root: HostPathBuf,
        opts: WalkOpts,
    },
    // ---- on a handle one of the calls above opened ----
    /// Write to a writer.
    Write {
        handle: u64,
        data: Bytes,
    },
    /// A writer's `sync_all`.
    SyncAll {
        handle: u64,
    },
    /// Up to `len` bytes from a reader (none: at its end).
    Read {
        handle: u64,
        len: usize,
    },
    /// Move a reader: answers its position.
    Seek {
        handle: u64,
        to: SeekTo,
    },
    /// A walk's next entries, up to `max`, waited for while it finds
    /// them; `end` once it is over (the handle is closed then).
    WalkNext {
        handle: u64,
        max: usize,
    },
    /// Let a handle go: a writer is closed, a walk stopped.
    Close {
        handle: u64,
    },
}

impl Call {
    /// Whether the call runs a program on the host (`sudo`): refused, as
    /// `proc.*` are, while the workspace is not trusted. Every other call
    /// reads or writes files, which a restricted workspace allows, as it
    /// does `fs.*`.
    pub fn runs_a_program(&self) -> bool {
        matches!(self, Call::SudoWrite { .. })
    }
}

/// What a [`Call`] answers when it succeeds.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Answer {
    Done,
    Style(PathStyle),
    Bytes(Bytes),
    Count(u64),
    Digest(ContentDigest),
    Metadata(FileMetadata),
    Entries(Vec<DirEntry>),
    Path(HostPathBuf),
    Paths(Vec<HostPathBuf>),
    Bool(bool),
    Uid(u32),
    Matches(Vec<SearchMatch>),
    Handle(u64),
    Position(u64),
    Walked { entries: Vec<Walked>, end: bool },
}

/// Why a [`Call`] failed: the filesystem's error, as the editor reads it
/// (its kind kept), or that a replacement would not be the same file.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
pub enum Failure {
    Io { kind: String, message: String },
    IdentityNotPreserved { hard_links: bool, message: String },
}

/// The answer to a [`Call`]: the request itself succeeds whenever the
/// server could make the call, and carries the filesystem's own result.
pub type Outcome = Result<Answer, Failure>;

/// The kinds of `io::Error` a filesystem reports, by the names they travel
/// as (their `Debug` names); any other is `Other`.
const KINDS: &[std::io::ErrorKind] = {
    use std::io::ErrorKind::*;
    &[
        NotFound,
        PermissionDenied,
        AlreadyExists,
        WouldBlock,
        NotADirectory,
        IsADirectory,
        DirectoryNotEmpty,
        ReadOnlyFilesystem,
        StaleNetworkFileHandle,
        InvalidInput,
        InvalidData,
        TimedOut,
        WriteZero,
        StorageFull,
        NotSeekable,
        QuotaExceeded,
        FileTooLarge,
        ResourceBusy,
        ExecutableFileBusy,
        CrossesDevices,
        TooManyLinks,
        InvalidFilename,
        ArgumentListTooLong,
        Interrupted,
        Unsupported,
        UnexpectedEof,
        OutOfMemory,
        BrokenPipe,
        ConnectionRefused,
        ConnectionReset,
        ConnectionAborted,
        NotConnected,
        Other,
    ]
};

/// The name an `io::Error`'s kind travels as (its `Debug` name).
pub fn io_kind_name(kind: std::io::ErrorKind) -> String {
    format!("{kind:?}")
}

/// The kind named `name` ([`io_kind_name`]); one not known here is `Other`.
pub fn io_kind_named(name: &str) -> std::io::ErrorKind {
    KINDS
        .iter()
        .copied()
        .find(|k| io_kind_name(*k) == name)
        .unwrap_or(std::io::ErrorKind::Other)
}

impl Failure {
    /// `e` as it travels.
    pub fn io(e: &std::io::Error) -> Failure {
        Failure::Io {
            kind: io_kind_name(e.kind()),
            message: e.to_string(),
        }
    }

    /// `e` as it travels.
    pub fn replace(e: &ReplaceError) -> Failure {
        match e {
            ReplaceError::Io(e) => Failure::io(e),
            ReplaceError::IdentityNotPreserved(loss) => Failure::IdentityNotPreserved {
                hard_links: matches!(loss, IdentityLoss::HardLinks),
                message: loss.to_string(),
            },
        }
    }

    /// The error the editor's file operations report.
    pub fn into_io(self) -> std::io::Error {
        match self {
            Failure::Io { kind, message } => std::io::Error::new(io_kind_named(&kind), message),
            Failure::IdentityNotPreserved { message, .. } => std::io::Error::other(message),
        }
    }

    /// The error `replace_file_preserving_identity` reports.
    pub fn into_replace(self) -> ReplaceError {
        match self {
            Failure::IdentityNotPreserved {
                hard_links: true, ..
            } => ReplaceError::IdentityNotPreserved(IdentityLoss::HardLinks),
            Failure::IdentityNotPreserved { message, .. } => ReplaceError::IdentityNotPreserved(
                IdentityLoss::Attributes(std::io::Error::other(message)),
            ),
            io => ReplaceError::Io(io.into_io()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A call goes as its method's name and its arguments, and comes back
    /// the same.
    #[test]
    fn a_call_travels_as_its_method_and_arguments() {
        let call = Call::ReadRange {
            path: HostPathBuf::from_path_buf("/srv/a.txt".into()),
            offset: 7,
            len: 3,
        };
        let v = serde_json::to_value(&call).unwrap();
        assert_eq!(
            v,
            serde_json::json!({"method": "read_range", "path": "/srv/a.txt", "offset": 7, "len": 3})
        );
        let back: Call = serde_json::from_value(v).unwrap();
        assert!(matches!(
            back,
            Call::ReadRange {
                offset: 7,
                len: 3,
                ..
            }
        ));

        let write = Call::WriteFile {
            path: HostPathBuf::from_path_buf("a".into()),
            data: Bytes(vec![0, 255, b'\n']),
        };
        let v = serde_json::to_value(&write).unwrap();
        assert_eq!(v["data"], "AP8K");
        match serde_json::from_value(v).unwrap() {
            Call::WriteFile { data, .. } => assert_eq!(data.0, vec![0, 255, b'\n']),
            other => panic!("{other:?}"),
        }
    }

    /// Metadata, entries and permissions keep what the editor reads of
    /// them.
    #[test]
    fn answers_keep_metadata_and_entries() {
        let modified = std::time::UNIX_EPOCH + std::time::Duration::from_millis(1_700_000_000_123);
        let meta = FileMetadata::new(42)
            .with_modified(modified)
            .with_hidden(true)
            .with_readonly(true)
            .with_permissions(FilePermissions::from_mode(0o100444));
        let entry = DirEntry::new_symlink(
            HostPathBuf::from_path_buf("/srv/link".into()),
            "link".into(),
            true,
        )
        .with_metadata(meta.clone());
        let answer: Outcome = Ok(Answer::Entries(vec![entry]));
        let back: Outcome = serde_json::from_str(&serde_json::to_string(&answer).unwrap()).unwrap();
        let Ok(Answer::Entries(entries)) = back else {
            panic!("{back:?}")
        };
        let e = &entries[0];
        assert_eq!(e.path.to_wire_string(), "/srv/link");
        assert!(e.is_symlink() && e.is_dir());
        let m = e.metadata.as_ref().unwrap();
        assert_eq!(m.size, 42);
        assert_eq!(m.modified, Some(modified));
        assert!(m.is_hidden && m.is_readonly);
        assert!(m.permissions.as_ref().unwrap().is_readonly());
        #[cfg(unix)]
        assert_eq!(m.permissions.as_ref().unwrap().mode(), 0o100444);
    }

    /// A failure keeps its kind, which the editor acts on (a missing file,
    /// a refused write, a name already taken), and a replacement that would
    /// not keep the file says why.
    #[test]
    fn a_failure_keeps_its_kind() {
        for kind in [
            std::io::ErrorKind::NotFound,
            std::io::ErrorKind::PermissionDenied,
            std::io::ErrorKind::AlreadyExists,
            std::io::ErrorKind::Unsupported,
        ] {
            let f = Failure::io(&std::io::Error::new(kind, "no"));
            let back: Failure = serde_json::from_str(&serde_json::to_string(&f).unwrap()).unwrap();
            let e = back.into_io();
            assert_eq!(e.kind(), kind);
            assert!(e.to_string().contains("no"));
        }
        let f = Failure::replace(&ReplaceError::IdentityNotPreserved(IdentityLoss::HardLinks));
        assert!(matches!(
            f.into_replace(),
            ReplaceError::IdentityNotPreserved(IdentityLoss::HardLinks)
        ));
    }

    /// Only `sudo_write` runs a program.
    #[test]
    fn only_sudo_write_runs_a_program() {
        let p = || HostPathBuf::from_path_buf("/etc/hosts".into());
        assert!(Call::SudoWrite {
            path: p(),
            data: Bytes::default(),
            mode: None,
            owner: None
        }
        .runs_a_program());
        for call in [
            Call::ReadFile { path: p() },
            Call::WriteFile {
                path: p(),
                data: Bytes::default(),
            },
            Call::RemoveFile { path: p() },
            Call::SetPermissions {
                path: p(),
                permissions: FilePermissions::from_mode(0o644),
            },
        ] {
            assert!(!call.runs_a_program(), "{call:?}");
        }
    }
}
