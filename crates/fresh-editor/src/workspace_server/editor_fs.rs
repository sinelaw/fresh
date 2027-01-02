//! The files of an editor attached to a workspace server in another
//! process: its [`FileSystem`] is the workspace's, each call made there
//! (`fs.call`, `protocol::fs`) by the workspace's own filesystem. Files a
//! call opens, and walks, stay open on the server; the writers, readers and
//! walks here only name them.

use std::io::{self, Read, Seek, Write};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use crate::model::filesystem::{
    ContentDigest, DirEntry, FileMetadata, FilePermissions, FileReader, FileSearchOptions,
    FileSystem, FileWriter, ReplaceError, SearchMatch, WalkEntry, WalkOptions, WriteOp,
};
use crate::model::host_path::{HostPath, HostPathBuf, PathStyle};
use crate::services::workspace_trust::WorkspaceTrust;
use crate::workspace_server::protocol::client::Client;
use crate::workspace_server::protocol::fs::{Answer, Bytes, Call, Failure, Patch, WalkOpts};
use crate::workspace_server::protocol::msg;

/// How many of a walk's entries one call takes at most.
const WALK_BATCH: usize = 1024;

/// What a writer keeps before it sends what was written.
const WRITE_BATCH: usize = 1 << 20;

/// The client the calls go through, and the editor's trust (what it trusts,
/// the server's workspace is trusted for: see `editor_client::trusted`).
#[derive(Clone)]
struct Link {
    client: Client,
    trust: Arc<WorkspaceTrust>,
}

impl Link {
    /// `call`, made by the server, waited for on the calling thread (a
    /// runtime's or not): the filesystem's answer or its error.
    fn call(&self, call: Call) -> io::Result<Answer> {
        let link = self.clone();
        block(async move { link.call_async(call).await })
    }

    async fn call_async(&self, call: Call) -> io::Result<Answer> {
        let req = msg::FsCall { call };
        crate::workspace_server::editor_client::trusted(&self.client, &self.trust, || {
            self.client.call(&req)
        })
        .await
        .map_err(|e| io::Error::other(format!("{e:#}")))?
        .map_err(Failure::into_io)
    }
}

/// `f` to its end on the calling thread: on a runtime of its own (its own
/// thread's, when this one is already a runtime's), so a request over HTTP
/// is made here whatever thread asks.
fn block<T: Send>(f: impl std::future::Future<Output = io::Result<T>> + Send) -> io::Result<T> {
    let run = move || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?
            .block_on(f)
    };
    // Only asked whether this thread is a runtime's: nothing is put on it.
    #[allow(clippy::disallowed_types)]
    let inside_a_runtime = tokio::runtime::Handle::try_current().is_ok();
    if inside_a_runtime {
        std::thread::scope(|s| {
            s.spawn(run)
                .join()
                .unwrap_or_else(|_| Err(io::Error::other("a filesystem call panicked")))
        })
    } else {
        run()
    }
}

/// An answer that is not the one its call gives.
fn unexpected(a: Answer) -> io::Error {
    io::Error::other(format!("fs.call: unexpected answer {a:?}"))
}

/// `$call`'s answer when it is `$pat`, as `$out`.
macro_rules! answer {
    ($link:expr, $call:expr, $pat:pat => $out:expr) => {
        match $link.call($call)? {
            $pat => Ok($out),
            other => Err(unexpected(other)),
        }
    };
}

fn own(p: &HostPath) -> HostPathBuf {
    p.to_host_path_buf()
}

/// The workspace's filesystem, on the server. What does not change while
/// the editor runs (its paths' style, the home folder, the user) is asked
/// once, when it is made.
pub struct ServerFileSystem {
    link: Link,
    label: String,
    style: PathStyle,
    home: Option<HostPathBuf>,
    uid: u32,
}

impl ServerFileSystem {
    /// The filesystem of `client`'s workspace, shown as `label`.
    pub async fn connect(
        client: Client,
        trust: Arc<WorkspaceTrust>,
        label: String,
    ) -> anyhow::Result<Self> {
        let link = Link { client, trust };
        let style = match link.call_async(Call::Style).await? {
            Answer::Style(s) => s,
            other => return Err(unexpected(other).into()),
        };
        let home = match link.call_async(Call::HomeDir).await {
            Ok(Answer::Path(p)) => Some(p),
            Ok(other) => return Err(unexpected(other).into()),
            Err(_) => None,
        };
        let uid = match link.call_async(Call::CurrentUid).await? {
            Answer::Uid(u) => u,
            other => return Err(unexpected(other).into()),
        };
        Ok(ServerFileSystem {
            link,
            label,
            style,
            home,
            uid,
        })
    }

    fn unit(&self, call: Call) -> io::Result<()> {
        answer!(self.link, call, Answer::Done => ())
    }

    fn bytes(&self, call: Call) -> io::Result<Vec<u8>> {
        answer!(self.link, call, Answer::Bytes(b) => b.0)
    }

    fn metadata_of(&self, call: Call) -> io::Result<FileMetadata> {
        answer!(self.link, call, Answer::Metadata(m) => m)
    }

    fn yes(&self, call: Call) -> io::Result<bool> {
        answer!(self.link, call, Answer::Bool(b) => b)
    }

    fn writer(&self, call: Call) -> io::Result<Box<dyn FileWriter>> {
        let handle = answer!(self.link, call, Answer::Handle(h) => h)?;
        Ok(Box::new(ServerWriter {
            link: self.link.clone(),
            handle,
            pending: std::sync::Mutex::new(Vec::new()),
        }))
    }
}

impl FileSystem for ServerFileSystem {
    fn style(&self) -> PathStyle {
        self.style
    }

    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
        self.bytes(Call::ReadFile { path: own(path) })
    }

    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
        self.bytes(Call::ReadRange {
            path: own(path),
            offset,
            len,
        })
    }

    fn count_line_feeds_in_range(
        &self,
        path: &HostPath,
        offset: u64,
        len: usize,
    ) -> io::Result<usize> {
        let call = Call::CountLineFeedsInRange {
            path: own(path),
            offset,
            len,
        };
        answer!(self.link, call, Answer::Count(n) => n as usize)
    }

    fn content_digest(&self, path: &HostPath) -> io::Result<ContentDigest> {
        answer!(self.link, Call::ContentDigest { path: own(path) }, Answer::Digest(d) => d)
    }

    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
        self.unit(Call::WriteFile {
            path: own(path),
            data: Bytes(data.to_vec()),
        })
    }

    fn replace_file_preserving_identity(
        &self,
        path: &HostPath,
        data: &[u8],
    ) -> Result<(), ReplaceError> {
        let req = msg::FsCall {
            call: Call::ReplaceFilePreservingIdentity {
                path: own(path),
                data: Bytes(data.to_vec()),
            },
        };
        let link = self.link.clone();
        let outcome = block(async move {
            crate::workspace_server::editor_client::trusted(&link.client, &link.trust, || {
                link.client.call(&req)
            })
            .await
            .map_err(|e| io::Error::other(format!("{e:#}")))
        })?;
        match outcome {
            Ok(Answer::Done) => Ok(()),
            Ok(other) => Err(ReplaceError::Io(unexpected(other))),
            Err(f) => Err(f.into_replace()),
        }
    }

    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.writer(Call::CreateFile { path: own(path) })
    }

    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        let handle =
            answer!(self.link, Call::OpenFile { path: own(path) }, Answer::Handle(h) => h)?;
        Ok(Box::new(ServerReader {
            link: self.link.clone(),
            handle,
        }))
    }

    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.writer(Call::OpenFileForWrite { path: own(path) })
    }

    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.writer(Call::OpenFileForAppend { path: own(path) })
    }

    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
        self.unit(Call::SetFileLength {
            path: own(path),
            len,
        })
    }

    fn write_patched(
        &self,
        src_path: &HostPath,
        dst_path: &HostPath,
        ops: &[WriteOp],
    ) -> io::Result<()> {
        let ops = ops
            .iter()
            .map(|op| match op {
                WriteOp::Copy { offset, len } => Patch::Copy {
                    offset: *offset,
                    len: *len,
                },
                WriteOp::Insert { data } => Patch::Insert {
                    data: Bytes(data.to_vec()),
                },
            })
            .collect();
        self.unit(Call::WritePatched {
            src: own(src_path),
            dst: own(dst_path),
            ops,
        })
    }

    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
        self.unit(Call::Rename {
            from: own(from),
            to: own(to),
        })
    }

    fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
        let call = Call::Copy {
            from: own(from),
            to: own(to),
        };
        answer!(self.link, call, Answer::Count(n) => n)
    }

    fn remove_file(&self, path: &HostPath) -> io::Result<()> {
        self.unit(Call::RemoveFile { path: own(path) })
    }

    fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
        self.unit(Call::RemoveDir { path: own(path) })
    }

    fn copy_dir_all(&self, src: &HostPath, dst: &HostPath) -> io::Result<()> {
        self.unit(Call::CopyDirAll {
            src: own(src),
            dst: own(dst),
        })
    }

    fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        self.metadata_of(Call::Metadata { path: own(path) })
    }

    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        self.metadata_of(Call::SymlinkMetadata { path: own(path) })
    }

    fn exists(&self, path: &HostPath) -> bool {
        self.yes(Call::Exists { path: own(path) }).unwrap_or(false)
    }

    fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
        self.yes(Call::IsDir { path: own(path) })
    }

    fn is_file(&self, path: &HostPath) -> io::Result<bool> {
        self.yes(Call::IsFile { path: own(path) })
    }

    fn is_writable(&self, path: &HostPath) -> bool {
        self.yes(Call::IsWritable { path: own(path) })
            .unwrap_or(false)
    }

    fn set_permissions(&self, path: &HostPath, permissions: &FilePermissions) -> io::Result<()> {
        self.unit(Call::SetPermissions {
            path: own(path),
            permissions: permissions.clone(),
        })
    }

    fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
        answer!(self.link, Call::ReadDir { path: own(path) }, Answer::Entries(e) => e)
    }

    fn create_dir(&self, path: &HostPath) -> io::Result<()> {
        self.unit(Call::CreateDir { path: own(path) })
    }

    fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
        self.unit(Call::CreateDirAll { path: own(path) })
    }

    fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
        answer!(self.link, Call::Canonicalize { path: own(path) }, Answer::Path(p) => p)
    }

    fn current_uid(&self) -> u32 {
        self.uid
    }

    fn is_owner(&self, path: &HostPath) -> bool {
        self.yes(Call::IsOwner { path: own(path) }).unwrap_or(true)
    }

    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.writer(Call::CreateNewFile { path: own(path) })
    }

    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.writer(Call::CreateNewPrivateFile { path: own(path) })
    }

    fn unique_temp_path(&self, dest_path: &HostPath) -> HostPathBuf {
        match self.link.call(Call::UniqueTempPath {
            dest: own(dest_path),
        }) {
            Ok(Answer::Path(p)) => p,
            // The server could not be asked (its connection went): the
            // trait has no error to give, so a name the server's filesystem
            // makes too, next to the file — which the write it is for then
            // fails to create, as this call failed.
            _ => crate::model::filesystem::sibling_temp_path(self.at(dest_path)),
        }
    }

    fn remote_connection_info(&self) -> Option<&str> {
        Some(&self.label)
    }

    /// The server's folders keep their decisions as this machine's do, by
    /// path: the label names the server's address, which changes from run
    /// to run, not the machine its folders are on. (The server's own trust,
    /// not this one, is what its workspace runs under.)
    fn trust_place(&self) -> Option<&str> {
        None
    }

    fn home_dir(&self) -> io::Result<HostPathBuf> {
        self.home
            .clone()
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "home directory not found"))
    }

    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &FileSearchOptions,
    ) -> io::Result<Vec<SearchMatch>> {
        let call = Call::SearchFile {
            path: own(path),
            pattern: pattern.to_string(),
            opts: opts.clone(),
        };
        answer!(self.link, call, Answer::Matches(m) => m)
    }

    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        self.unit(Call::SudoWrite {
            path: own(path),
            data: Bytes(data.to_vec()),
            mode,
            owner,
        })
    }

    fn walk(
        &self,
        root: &HostPath,
        opts: &WalkOptions<'_>,
        cancel: &AtomicBool,
        on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
    ) -> io::Result<()> {
        let call = Call::Walk {
            root: own(root),
            opts: WalkOpts {
                skip_dirs: opts.skip_dirs.iter().map(|s| s.to_string()).collect(),
                include_hidden: opts.include_hidden,
                include_dirs: opts.include_dirs,
                max_depth: opts.max_depth,
                max_entries: opts.max_entries,
            },
        };
        let handle = answer!(self.link, call, Answer::Handle(h) => h)?;
        // Stopped here: the server's walk is let go.
        let stop = || {
            if let Err(e) = self.link.call(Call::Close { handle }) {
                tracing::debug!("workspace server: a walk was not let go: {e}");
            }
            Ok(())
        };
        loop {
            if cancel.load(Ordering::Relaxed) {
                return stop();
            }
            let next = Call::WalkNext {
                handle,
                max: WALK_BATCH,
            };
            let (entries, end) =
                answer!(self.link, next, Answer::Walked { entries, end } => (entries, end))?;
            for e in entries {
                if cancel.load(Ordering::Relaxed) {
                    return if end { Ok(()) } else { stop() };
                }
                let go_on = on_entry(WalkEntry {
                    path: &e.path,
                    rel: &e.rel,
                    entry_type: e.entry_type,
                    metadata: e.metadata,
                });
                if !go_on {
                    return if end { Ok(()) } else { stop() };
                }
            }
            if end {
                return Ok(());
            }
        }
    }

    fn find_up(
        &self,
        start: &HostPath,
        markers: &[&str],
        max_dirs: Option<usize>,
    ) -> io::Result<Vec<HostPathBuf>> {
        let call = Call::FindUp {
            start: own(start),
            markers: markers.iter().map(|m| m.to_string()).collect(),
            max_dirs,
        };
        answer!(self.link, call, Answer::Paths(p) => p)
    }
}

/// A file open for writing on the server. What is written is sent a batch
/// at a time, and before it is synced or let go.
struct ServerWriter {
    link: Link,
    handle: u64,
    /// Written, not sent yet. (`sync_all` takes `&self`.)
    pending: std::sync::Mutex<Vec<u8>>,
}

impl ServerWriter {
    fn send_pending(&self) -> io::Result<()> {
        let data = std::mem::take(&mut *self.pending.lock().unwrap_or_else(|e| e.into_inner()));
        if data.is_empty() {
            return Ok(());
        }
        answer!(self.link, Call::Write { handle: self.handle, data: Bytes(data) }, Answer::Done => ())
    }
}

impl Write for ServerWriter {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        let full = {
            let mut pending = self.pending.lock().unwrap_or_else(|e| e.into_inner());
            pending.extend_from_slice(buf);
            pending.len() >= WRITE_BATCH
        };
        if full {
            self.send_pending()?;
        }
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        self.send_pending()
    }
}

impl FileWriter for ServerWriter {
    fn sync_all(&self) -> io::Result<()> {
        self.send_pending()?;
        answer!(self.link, Call::SyncAll { handle: self.handle }, Answer::Done => ())
    }
}

impl Drop for ServerWriter {
    fn drop(&mut self) {
        // As a file closed without a flush: what fails now is not reported.
        let sent = self.send_pending();
        let closed = self.link.call(Call::Close {
            handle: self.handle,
        });
        if let Err(e) = sent.and(closed.map(|_| ())) {
            tracing::warn!("workspace server: a file written there was not closed: {e}");
        }
    }
}

/// A file open for reading on the server.
struct ServerReader {
    link: Link,
    handle: u64,
}

impl Read for ServerReader {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        let call = Call::Read {
            handle: self.handle,
            len: buf.len(),
        };
        let got = answer!(self.link, call, Answer::Bytes(b) => b.0)?;
        let n = got.len().min(buf.len());
        buf[..n].copy_from_slice(&got[..n]);
        Ok(n)
    }
}

impl Seek for ServerReader {
    fn seek(&mut self, pos: io::SeekFrom) -> io::Result<u64> {
        let call = Call::Seek {
            handle: self.handle,
            to: pos.into(),
        };
        answer!(self.link, call, Answer::Position(p) => p)
    }
}

impl FileReader for ServerReader {}

impl Drop for ServerReader {
    fn drop(&mut self) {
        if let Err(e) = self.link.call(Call::Close {
            handle: self.handle,
        }) {
            tracing::debug!("workspace server: a file read there was not closed: {e}");
        }
    }
}
