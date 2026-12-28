//! Remote filesystem implementation
//!
//! Implements the FileSystem trait for remote operations via SSH agent.

use crate::model::filesystem::{
    ContentDigest, DirEntry, EntryType, FileMetadata, FilePermissions, FileReader, FileSystem,
    FileWriter, WriteOp,
};
use crate::services::remote::channel::{AgentChannel, ChannelError};
use crate::services::remote::protocol::{
    append_params, count_lf_params, decode_base64, digest_params, ls_params, patch_params,
    read_params, stat_params, sudo_write_params, truncate_params, write_params, PatchOp,
    RemoteDirEntry, RemoteMetadata,
};
use fresh_editor_core::model::host_path::{HostPath, HostPathBuf, PathStyle};
use std::io::{self, Cursor, Read, Seek, Write};
use std::path::PathBuf;
use std::sync::{Arc, OnceLock};
use std::time::{Duration, UNIX_EPOCH};

/// Static per-connection system info fetched once from the agent's `info`
/// response. `$HOME` and the temp dir don't change over a session, so they are
/// cached — the sync `FileSystem` accessors that need them
/// ([`RemoteFileSystem::home_dir`] / [`RemoteFileSystem::unique_temp_path`])
/// run on the editor thread, and issuing a blocking request there would hang
/// the whole single-threaded UI for the full request timeout when the link is
/// unresponsive (issue: web editor freezes on switching to an unreachable SSH
/// workspace).
#[derive(Debug, Clone)]
struct RemoteSysInfo {
    /// Remote `$HOME`, when the agent reported one.
    home: Option<PathBuf>,
    /// Remote temp dir (agent's `tempfile.gettempdir()`), `/tmp` fallback.
    temp_dir: PathBuf,
    /// The rules this host's paths follow, from the `sep` the agent reported
    /// (`os.sep`, evaluated *on the host*). `None` when an older agent did
    /// not send it.
    style: Option<PathStyle>,
}

/// Remote filesystem that communicates with the Python agent
pub struct RemoteFileSystem {
    channel: Arc<AgentChannel>,
    /// Display string for the connection
    connection_string: String,
    /// Cached `info` snapshot (see [`RemoteSysInfo`]). Primed once on the
    /// connect worker by [`RemoteFileSystem::prime_sys_info`]; read lock-free
    /// thereafter so the editor-thread accessors that need `$HOME` / the temp
    /// dir don't issue a blocking round-trip on the hot path.
    sys_info: Arc<OnceLock<RemoteSysInfo>>,
}

impl RemoteFileSystem {
    /// Create a new remote filesystem from an agent channel
    pub fn new(channel: Arc<AgentChannel>, connection_string: String) -> Self {
        Self {
            channel,
            connection_string,
            sys_info: Arc::new(OnceLock::new()),
        }
    }

    /// Parse the agent `info` response into the cached [`RemoteSysInfo`].
    fn parse_sys_info(info: &serde_json::Value) -> RemoteSysInfo {
        RemoteSysInfo {
            home: info.get("home").and_then(|v| v.as_str()).map(PathBuf::from),
            temp_dir: Self::parse_temp_dir_from_info(Some(info)),
            style: info
                .get("sep")
                .and_then(|v| v.as_str())
                .and_then(PathStyle::from_separator),
        }
    }

    /// Fetch the static `info` (home / temp dir) once and cache it, awaiting
    /// the agent's reply. Call this on the **connect worker** (never the editor
    /// thread): it doubles as a liveness gate — a host that completed the SSH
    /// handshake but can't answer the agent (a stalled/half-open link) makes
    /// this error, letting the caller refuse to promote a session that would
    /// otherwise block the editor thread on the request timeout for every
    /// subsequent file op. Once it succeeds, `home_dir` / `unique_temp_path`
    /// serve from the cache and never touch the link again.
    pub async fn prime_sys_info(&self) -> io::Result<()> {
        if self.sys_info.get().is_some() {
            return Ok(());
        }
        let resp = self
            .channel
            .request("info", serde_json::json!({}))
            .await
            .map_err(Self::to_io_error)?;
        // A concurrent prime may have set it first; either snapshot is fine.
        #[allow(clippy::let_underscore_must_use)]
        let _ = self.sys_info.set(Self::parse_sys_info(&resp));
        Ok(())
    }

    /// The connection's static `info` (home / temp dir): the value cached at
    /// connect time when present, else a one-shot blocking fetch that caches
    /// its result. On the SSH connect path `prime_sys_info` primes this ahead
    /// of time, so the editor-thread callers (`home_dir` during workspace
    /// restore / file open, the file-explorer root) hit the cache and never
    /// block. The blocking branch is only reached by a directly-constructed
    /// filesystem (the `--remote` CLI startup, tests), where a synchronous
    /// resolve is expected and there is no editor loop to stall.
    fn sys_info(&self) -> Option<RemoteSysInfo> {
        if let Some(info) = self.sys_info.get() {
            return Some(info.clone());
        }
        let resp = self
            .channel
            .request_blocking("info", serde_json::json!({}))
            .ok()?;
        let info = Self::parse_sys_info(&resp);
        // A concurrent prime may have set it first; either snapshot is fine.
        #[allow(clippy::let_underscore_must_use)]
        let _ = self.sys_info.set(info.clone());
        Some(info)
    }

    /// Get the connection string for display
    pub fn connection_string(&self) -> &str {
        &self.connection_string
    }

    /// Check if connected
    pub fn is_connected(&self) -> bool {
        self.channel.is_connected()
    }

    /// Extract the remote temp directory from an agent `info` response.
    /// Falls back to `/tmp` if the response is missing or doesn't contain `temp_dir`.
    fn parse_temp_dir_from_info(info: Option<&serde_json::Value>) -> PathBuf {
        info.and_then(|r| {
            r.get("temp_dir")
                .and_then(|v| v.as_str())
                .map(PathBuf::from)
        })
        .unwrap_or_else(|| PathBuf::from("/tmp"))
    }

    /// Convert a ChannelError to io::Error
    fn to_io_error(e: ChannelError) -> io::Error {
        match e {
            ChannelError::Io(e) => e,
            ChannelError::Remote(msg) => {
                let kind = if msg.contains("not found") || msg.contains("No such file") {
                    io::ErrorKind::NotFound
                } else if msg.contains("permission denied") {
                    io::ErrorKind::PermissionDenied
                } else if msg.contains("is a directory") {
                    io::ErrorKind::IsADirectory
                } else if msg.contains("not a directory") {
                    io::ErrorKind::NotADirectory
                } else {
                    io::ErrorKind::Other
                };
                io::Error::new(kind, msg)
            }
            e => io::Error::other(e.to_string()),
        }
    }

    /// Convert remote metadata to FileMetadata
    fn convert_metadata(rm: &RemoteMetadata, name: &str) -> FileMetadata {
        let modified = if rm.mtime > 0 {
            Some(UNIX_EPOCH + Duration::from_secs(rm.mtime as u64))
        } else {
            None
        };

        let is_hidden = name.starts_with('.');
        let permissions = FilePermissions::from_mode(rm.mode);

        // Writability is a question about the *remote* user, so the agent
        // answers it. The local euid and groups are no evidence: the SSH user
        // usually has a different uid, and every file it owns would read as
        // someone else's (#2944).
        let is_readonly = match rm.writable {
            Some(writable) => !writable,
            None => Self::readonly_from_mode(rm, &permissions),
        };

        let mut meta = FileMetadata::new(rm.size)
            .with_hidden(is_hidden)
            .with_readonly(is_readonly)
            .with_permissions(permissions);

        if let Some(m) = modified {
            meta = meta.with_modified(m);
        }

        #[cfg(unix)]
        {
            meta.uid = Some(rm.uid);
            meta.gid = Some(rm.gid);
        }

        meta
    }

    /// The fallback for an agent that does not report `writable`: the mode
    /// bits, judged against the local user. Wrong whenever the remote user's
    /// uid differs, which is why the agent's answer is preferred.
    fn readonly_from_mode(rm: &RemoteMetadata, permissions: &FilePermissions) -> bool {
        #[cfg(unix)]
        {
            let (euid, user_groups) =
                crate::model::filesystem::StdFileSystem::current_user_groups();
            permissions.is_readonly_for_user(euid, rm.uid, rm.gid, &user_groups)
        }
        #[cfg(not(unix))]
        {
            let _ = rm;
            permissions.is_readonly()
        }
    }

    /// Convert remote dir entry to DirEntry
    fn convert_dir_entry(re: &RemoteDirEntry) -> DirEntry {
        let entry_type = if re.link {
            EntryType::Symlink
        } else if re.dir {
            EntryType::Directory
        } else {
            EntryType::File
        };

        let modified = if re.mtime > 0 {
            Some(UNIX_EPOCH + Duration::from_secs(re.mtime as u64))
        } else {
            None
        };

        let is_hidden = re.name.starts_with('.');
        let permissions = FilePermissions::from_mode(re.mode);
        let is_readonly = permissions.is_readonly();

        let mut metadata = FileMetadata::new(re.size)
            .with_hidden(is_hidden)
            .with_readonly(is_readonly)
            .with_permissions(permissions);

        if let Some(m) = modified {
            metadata = metadata.with_modified(m);
        }

        let mut entry = DirEntry::new(
            HostPathBuf::from_os_string(std::ffi::OsString::from(&re.path)),
            re.name.clone(),
            entry_type,
        );
        entry.metadata = Some(metadata);
        entry.symlink_target_is_dir = re.link_dir;

        entry
    }
}

/// A SHA-256 as the agent reports it: 64 hex digits.
fn parse_sha256_hex(hex: &str) -> Option<[u8; 32]> {
    let digits = hex.as_bytes();
    // `from_str_radix` alone would take a sign ("+f").
    if digits.len() != 64 || !digits.iter().all(u8::is_ascii_hexdigit) {
        return None;
    }
    let mut out = [0u8; 32];
    for (byte, pair) in out.iter_mut().zip(digits.chunks_exact(2)) {
        let pair = std::str::from_utf8(pair).ok()?;
        *byte = u8::from_str_radix(pair, 16).ok()?;
    }
    Some(out)
}

impl FileSystem for RemoteFileSystem {
    /// What the host said, not what this client runs.
    ///
    /// The agent evaluates `os.sep` on the host and reports it in `info`, so
    /// this is told rather than inferred. An agent too old to send it leaves
    /// `None`, and then POSIX is the answer: every SSH host that has ever
    /// worked with this editor is POSIX, and the alternative — the *client's*
    /// platform — is the bug sinelaw/fresh#3758 was about. It is a documented
    /// default for one missing field, not a guess at a path's spelling.
    fn style(&self) -> PathStyle {
        self.sys_info()
            .and_then(|info| info.style)
            .unwrap_or(PathStyle::Posix)
    }

    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
        let path_str = path.to_wire_string();
        let (data_chunks, _result) = self
            .channel
            .request_with_data_blocking("read", read_params(&path_str, None, None))
            .map_err(Self::to_io_error)?;

        // Collect all streaming data chunks
        let mut content = Vec::new();
        for chunk in data_chunks {
            if let Some(b64) = chunk.get("data").and_then(|v| v.as_str()) {
                let decoded = decode_base64(b64)
                    .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))?;
                content.extend(decoded);
            }
        }

        Ok(content)
    }

    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
        let path_str = path.to_wire_string();
        let (data_chunks, result) = self
            .channel
            .request_with_data_blocking("read", read_params(&path_str, Some(offset), Some(len)))
            .map_err(Self::to_io_error)?;

        // Collect all streaming data chunks
        let mut content = Vec::new();
        for chunk in data_chunks {
            if let Some(b64) = chunk.get("data").and_then(|v| v.as_str()) {
                let decoded = decode_base64(b64)
                    .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))?;
                content.extend(decoded);
            }
        }

        // Get the size reported by the agent (how many bytes it actually read from the file)
        let agent_reported_size = result
            .get("size")
            .and_then(|v| v.as_u64())
            .map(|s| s as usize);

        // Validate that we received the expected number of bytes.
        // This matches LocalFileSystem::read_range which uses read_exact.
        // Short reads indicate file truncation, race conditions, or metadata mismatch.
        if content.len() != len {
            return Err(io::Error::new(
                io::ErrorKind::UnexpectedEof,
                format!(
                    "read_range: expected {} bytes at offset {}, got {} (agent reported: {:?}, path: {})",
                    len,
                    offset,
                    content.len(),
                    agent_reported_size,
                    path_str
                ),
            ));
        }

        Ok(content)
    }

    fn count_line_feeds_in_range(
        &self,
        path: &HostPath,
        offset: u64,
        len: usize,
    ) -> io::Result<usize> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("count_lf", count_lf_params(&path_str, offset, len))
            .map_err(Self::to_io_error)?;

        result
            .get("count")
            .and_then(|v| v.as_u64())
            .map(|c| c as usize)
            .ok_or_else(|| {
                io::Error::new(
                    io::ErrorKind::InvalidData,
                    "missing count in count_lf response",
                )
            })
    }

    fn content_digest(&self, path: &HostPath) -> io::Result<ContentDigest> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("digest", digest_params(&path_str))
            .map_err(Self::to_io_error)?;

        let invalid = |what: &str| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                format!("{what} in digest response"),
            )
        };
        let size = result
            .get("size")
            .and_then(|v| v.as_u64())
            .ok_or_else(|| invalid("missing size"))?;
        let hex = result
            .get("sha256")
            .and_then(|v| v.as_str())
            .ok_or_else(|| invalid("missing sha256"))?;
        let sha256 = parse_sha256_hex(hex).ok_or_else(|| invalid("malformed sha256"))?;
        Ok(ContentDigest { size, sha256 })
    }

    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
        let path_str = path.to_wire_string();
        self.channel
            .request_blocking("write", write_params(&path_str, data))
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        // Create an empty file first
        self.write_file(path, &[])?;
        Ok(Box::new(RemoteFileWriter::new(
            self.channel.clone(),
            path.to_host_path_buf(),
        )))
    }

    /// The agent protocol has no exclusive create, so this can't be done
    /// without racing. Nothing on a remote host needs it: saves there go
    /// through `write_file` / `write_patched`, never a sudo temp file or an
    /// in-place staging copy.
    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Err(io::Error::new(
            io::ErrorKind::Unsupported,
            format!(
                "exclusive create of {} is not supported on a remote host",
                path.display()
            ),
        ))
    }

    /// See [`Self::create_new_file`].
    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.create_new_file(path)
    }

    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        // Read the entire file into memory for seeking
        let data = self.read_file(path)?;
        Ok(Box::new(RemoteFileReader::new(data)))
    }

    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        Ok(Box::new(RemoteFileWriter::new(
            self.channel.clone(),
            path.to_host_path_buf(),
        )))
    }

    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        // Use append-only writer that sends only new data
        Ok(Box::new(AppendingRemoteFileWriter::new(
            self.channel.clone(),
            path.to_host_path_buf(),
        )))
    }

    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
        let path_str = path.to_wire_string();
        self.channel
            .request_blocking("truncate", truncate_params(&path_str, len))
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn write_patched(
        &self,
        src_path: &HostPath,
        dst_path: &HostPath,
        ops: &[WriteOp],
    ) -> io::Result<()> {
        // Convert WriteOps to protocol PatchOps
        let patch_ops: Vec<PatchOp> = ops
            .iter()
            .map(|op| match op {
                WriteOp::Copy { offset, len } => PatchOp::copy(*offset, *len),
                WriteOp::Insert { data } => PatchOp::insert(data),
            })
            .collect();

        let src_str = src_path.to_wire_string();
        let dst_str = dst_path.to_wire_string();
        let dst_param = if src_path == dst_path {
            None
        } else {
            Some(dst_str.as_ref())
        };

        self.channel
            .request_blocking("patch", patch_params(&src_str, dst_param, &patch_ops))
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
        let params = serde_json::json!({
            "from": from.to_wire_string(),
            "to": to.to_wire_string()
        });
        self.channel
            .request_blocking("mv", params)
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
        let params = serde_json::json!({
            "from": from.to_wire_string(),
            "to": to.to_wire_string()
        });
        let result = self
            .channel
            .request_blocking("cp", params)
            .map_err(Self::to_io_error)?;

        Ok(result.get("size").and_then(|v| v.as_u64()).unwrap_or(0))
    }

    fn remove_file(&self, path: &HostPath) -> io::Result<()> {
        let params = serde_json::json!({"path": path.to_wire_string()});
        self.channel
            .request_blocking("rm", params)
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
        let params = serde_json::json!({"path": path.to_wire_string()});
        self.channel
            .request_blocking("rmdir", params)
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("stat", stat_params(&path_str, true))
            .map_err(Self::to_io_error)?;

        let rm: RemoteMetadata = serde_json::from_value(result)
            .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))?;

        let name = self
            .at(path)
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default();
        Ok(Self::convert_metadata(&rm, &name))
    }

    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("stat", stat_params(&path_str, false))
            .map_err(Self::to_io_error)?;

        let rm: RemoteMetadata = serde_json::from_value(result)
            .map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))?;

        let name = self
            .at(path)
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default();
        Ok(Self::convert_metadata(&rm, &name))
    }

    fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("stat", stat_params(&path_str, true))
            .map_err(Self::to_io_error)?;

        Ok(result.get("dir").and_then(|v| v.as_bool()).unwrap_or(false))
    }

    fn is_file(&self, path: &HostPath) -> io::Result<bool> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("stat", stat_params(&path_str, true))
            .map_err(Self::to_io_error)?;

        Ok(result
            .get("file")
            .and_then(|v| v.as_bool())
            .unwrap_or(false))
    }

    /// One request instead of one per ancestor. The default implementation
    /// would issue a `stat` per directory per marker, and every one of those
    /// is a blocking round trip on the editor thread — an unacceptable cost
    /// on the file-open path, which is where this is called from.
    fn find_up(
        &self,
        start: &HostPath,
        markers: &[&str],
        max_dirs: Option<usize>,
    ) -> io::Result<Vec<HostPathBuf>> {
        let params = serde_json::json!({
            "path": start.to_wire_string(),
            "markers": markers,
            "max_dirs": max_dirs,
        });
        let result = self
            .channel
            .request_blocking("find_up", params)
            .map_err(Self::to_io_error)?;

        Ok(result
            .get("dirs")
            .and_then(|v| v.as_array())
            .map(|dirs| {
                dirs.iter()
                    .filter_map(|d| d.as_str())
                    .map(|d| HostPathBuf::from_os_string(std::ffi::OsString::from(d)))
                    .collect()
            })
            .unwrap_or_default())
    }

    fn set_permissions(&self, path: &HostPath, permissions: &FilePermissions) -> io::Result<()> {
        #[cfg(unix)]
        {
            let params = serde_json::json!({
                "path": path.to_wire_string(),
                "mode": permissions.mode()
            });
            self.channel
                .request_blocking("chmod", params)
                .map_err(Self::to_io_error)?;
        }
        #[cfg(not(unix))]
        {
            let _ = (path, permissions);
        }
        Ok(())
    }

    fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
        let path_str = path.to_wire_string();
        let result = self
            .channel
            .request_blocking("ls", ls_params(&path_str))
            .map_err(Self::to_io_error)?;

        let entries: Vec<RemoteDirEntry> = result
            .get("entries")
            .and_then(|v| serde_json::from_value(v.clone()).ok())
            .unwrap_or_default();

        Ok(entries.iter().map(Self::convert_dir_entry).collect())
    }

    fn create_dir(&self, path: &HostPath) -> io::Result<()> {
        let params = serde_json::json!({"path": path.to_wire_string()});
        self.channel
            .request_blocking("mkdir", params)
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
        let params = serde_json::json!({
            "path": path.to_wire_string(),
            "parents": true
        });
        self.channel
            .request_blocking("mkdir", params)
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
        let params = serde_json::json!({"path": path.to_wire_string()});
        let result = self
            .channel
            .request_blocking("realpath", params)
            .map_err(Self::to_io_error)?;

        let canonical = result.get("path").and_then(|v| v.as_str()).ok_or_else(|| {
            io::Error::new(io::ErrorKind::InvalidData, "missing path in response")
        })?;

        Ok(HostPathBuf::from_os_string(std::ffi::OsString::from(
            canonical,
        )))
    }

    fn current_uid(&self) -> u32 {
        // We don't know the remote user's UID easily, return 0
        // This is used for ownership checks which we skip for remote
        0
    }

    fn remote_connection_info(&self) -> Option<&str> {
        Some(&self.connection_string)
    }

    fn is_remote_connected(&self) -> bool {
        self.channel.is_connected()
    }

    fn remote_channel_id(&self) -> Option<u64> {
        Some(self.channel.id())
    }

    fn remote_reconnect_notify(&self) -> Option<std::sync::Arc<tokio::sync::Notify>> {
        Some(self.channel.reconnect_notify())
    }

    fn retry_remote_connection(&self) {
        self.channel.ask_retry()
    }

    fn take_remote_retry_failure(&self) -> Option<String> {
        self.channel.take_retry_failure()
    }

    fn home_dir(&self) -> io::Result<HostPathBuf> {
        // Served from the connect-time cache on the hot path (workspace
        // restore / file open / file explorer), so the editor thread doesn't
        // block; see `sys_info`. A remote that couldn't answer `info` never
        // gets this far — the connect-time liveness gate (`prime_sys_info`)
        // rejects it before the session is promoted.
        self.sys_info()
            .and_then(|info| info.home)
            .map(HostPathBuf::from_path_buf)
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "remote home directory unknown"))
    }

    fn unique_temp_path(&self, dest_path: &HostPath) -> HostPathBuf {
        // Use the remote system's temp directory instead of hardcoding /tmp,
        // which doesn't exist on Windows remotes. Served from the connect-time
        // cache when primed (see `sys_info`); falls back to /tmp if the info
        // request fails (e.g. older agent without temp_dir support).
        let temp_dir = HostPathBuf::from_path_buf(
            self.sys_info()
                .map(|i| i.temp_dir)
                .unwrap_or_else(|| PathBuf::from("/tmp")),
        );
        let timestamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        self.at(&temp_dir).join_name(std::ffi::OsStr::new(&format!(
            "{}-{}-{}.tmp",
            crate::model::filesystem::temp_name_stem(self.at(dest_path)),
            std::process::id(),
            timestamp
        )))
    }

    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &crate::model::filesystem::FileSearchOptions,
    ) -> io::Result<Vec<crate::model::filesystem::SearchMatch>> {
        // Skipped as the local search skips it, without asking the agent.
        if crate::model::filesystem::has_binary_extension(self.at(path)) {
            return Ok(vec![]);
        }
        let path_str = path.to_wire_string();
        let params = serde_json::json!({
            "path": path_str,
            "pattern": pattern,
            "fixed_string": opts.fixed_string,
            "case_sensitive": opts.case_sensitive,
            "whole_word": opts.whole_word,
            "max_matches": opts.max_matches,
            "max_file_size": crate::model::filesystem::MAX_PROJECT_SEARCH_FILE_SIZE,
            "context_bytes": crate::model::buffer::MATCH_CONTEXT,
        });

        let result = self
            .channel
            .request_blocking("search_file", params)
            .map_err(Self::to_io_error)?;

        let matches: Vec<crate::model::filesystem::SearchMatch> = result
            .get("matches")
            .and_then(|v| v.as_array())
            .map(|arr| {
                arr.iter()
                    .filter_map(|m| {
                        Some(crate::model::filesystem::SearchMatch {
                            byte_offset: m.get("byte_offset")?.as_u64()? as usize,
                            length: m.get("length")?.as_u64()? as usize,
                            line: m.get("line")?.as_u64()? as usize,
                            column: m.get("column")?.as_u64()? as usize,
                            context: m.get("context")?.as_str()?.to_string(),
                            context_offset: m.get("context_offset")?.as_u64()? as usize,
                        })
                    })
                    .collect()
            })
            .unwrap_or_default();

        Ok(matches)
    }

    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        let path_str = path.to_wire_string();
        self.channel
            .request_blocking(
                "sudo_write",
                sudo_write_params(&path_str, data, mode, owner),
            )
            .map_err(Self::to_io_error)?;
        Ok(())
    }

    fn walk(
        &self,
        root: &HostPath,
        opts: &fresh_editor_core::model::filesystem::WalkOptions<'_>,
        cancel: &std::sync::atomic::AtomicBool,
        on_entry: &mut dyn FnMut(fresh_editor_core::model::filesystem::WalkEntry<'_>) -> bool,
    ) -> io::Result<()> {
        use fresh_editor_core::model::filesystem::{EntryType, FileMetadata, WalkEntry};

        let path_str = root.to_wire_string();
        let params = serde_json::json!({
            "path": path_str,
            "skip_dirs": opts.skip_dirs,
            "include_hidden": opts.include_hidden,
            "include_dirs": opts.include_dirs,
            "max_depth": opts.max_depth,
            "max_files": opts.max_entries,
        });

        // The agent walks server-side and streams batches with the metadata it
        // already stat'd. A new `walk_entries` method rather than new params
        // on `walk_files`: an old agent would ignore them and stream an empty
        // result, whereas an unknown method fails loudly. The id lets a
        // consumer that stops reading cancel the producer.
        let (request_id, mut data_rx, result_rx) = self
            .channel
            .request_streaming_id_blocking("walk_entries", params)
            .map_err(Self::to_io_error)?;

        // `recv_chunk_blocking` also notices a gone caller and a quiet machine.
        loop {
            let data = match crate::services::remote::channel::recv_chunk_blocking(
                &mut data_rx,
                cancel,
                crate::services::remote::channel::STREAM_IDLE_TIMEOUT,
            ) {
                crate::services::remote::channel::ChunkWait::Data(data) => data,
                crate::services::remote::channel::ChunkWait::Closed => break,
                crate::services::remote::channel::ChunkWait::Cancelled => {
                    self.channel.cancel_detached(request_id);
                    drop(data_rx);
                    drop(result_rx);
                    return Ok(());
                }
                crate::services::remote::channel::ChunkWait::Idle => {
                    self.channel.cancel_detached(request_id);
                    drop(data_rx);
                    drop(result_rx);
                    // An error, not a short answer: a truncated walk must not look complete.
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::TimedOut,
                        format!(
                            "{}: the machine stopped sending entries",
                            root.to_wire_string()
                        ),
                    ));
                }
            };

            let Some(entries) = data.get("entries").and_then(|v| v.as_array()) else {
                continue;
            };
            for entry in entries {
                if cancel.load(std::sync::atomic::Ordering::Relaxed) {
                    self.channel.cancel_detached(request_id);
                    drop(data_rx);
                    drop(result_rx);
                    return Ok(());
                }
                let Some(rel) = entry.get("rel").and_then(|v| v.as_str()) else {
                    continue;
                };
                let abs = self.at(root).join_rel(rel);
                let entry_type = match entry.get("kind").and_then(|v| v.as_str()) {
                    Some("dir") => EntryType::Directory,
                    Some("symlink") => EntryType::Symlink,
                    _ => EntryType::File,
                };
                let mut metadata =
                    FileMetadata::new(entry.get("size").and_then(|v| v.as_u64()).unwrap_or(0));
                metadata.modified = entry
                    .get("mtime")
                    .and_then(|v| v.as_f64())
                    .and_then(|mtime| {
                        std::time::UNIX_EPOCH
                            .checked_add(std::time::Duration::from_secs_f64(mtime.max(0.0)))
                    });

                if !on_entry(WalkEntry {
                    path: abs.as_host_path(),
                    rel,
                    entry_type,
                    metadata,
                }) {
                    self.channel.cancel_detached(request_id);
                    drop(data_rx);
                    drop(result_rx);
                    return Ok(());
                }
            }
        }

        // Drain the final result; the channel may already be closed, which is fine.
        drop(result_rx.blocking_recv());
        Ok(())
    }
}

/// Remote file reader - wraps in-memory data
struct RemoteFileReader {
    cursor: Cursor<Vec<u8>>,
}

impl RemoteFileReader {
    fn new(data: Vec<u8>) -> Self {
        Self {
            cursor: Cursor::new(data),
        }
    }
}

impl Read for RemoteFileReader {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        self.cursor.read(buf)
    }
}

impl Seek for RemoteFileReader {
    fn seek(&mut self, pos: io::SeekFrom) -> io::Result<u64> {
        self.cursor.seek(pos)
    }
}

impl FileReader for RemoteFileReader {}

/// Remote file writer - buffers writes and flushes on sync
struct RemoteFileWriter {
    channel: Arc<AgentChannel>,
    path: HostPathBuf,
    buffer: Vec<u8>,
}

impl RemoteFileWriter {
    fn new(channel: Arc<AgentChannel>, path: HostPathBuf) -> Self {
        Self {
            channel,
            path,
            buffer: Vec::new(),
        }
    }
}

impl Write for RemoteFileWriter {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.buffer.extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        // Flush is a no-op; actual write happens on sync_all
        Ok(())
    }
}

impl FileWriter for RemoteFileWriter {
    fn sync_all(&self) -> io::Result<()> {
        let path_str = self.path.to_wire_string();
        self.channel
            .request_blocking("write", write_params(&path_str, &self.buffer))
            .map_err(RemoteFileSystem::to_io_error)?;
        Ok(())
    }
}

/// Remote file writer for append operations - only sends new data
struct AppendingRemoteFileWriter {
    channel: Arc<AgentChannel>,
    path: HostPathBuf,
    buffer: Vec<u8>,
}

impl AppendingRemoteFileWriter {
    fn new(channel: Arc<AgentChannel>, path: HostPathBuf) -> Self {
        Self {
            channel,
            path,
            buffer: Vec::new(),
        }
    }
}

impl Write for AppendingRemoteFileWriter {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.buffer.extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl FileWriter for AppendingRemoteFileWriter {
    fn sync_all(&self) -> io::Result<()> {
        if self.buffer.is_empty() {
            return Ok(());
        }
        let path_str = self.path.to_wire_string();
        self.channel
            .request_blocking("append", append_params(&path_str, &self.buffer))
            .map_err(RemoteFileSystem::to_io_error)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Exactly 64 hex digits: no sign, no whitespace, no other length.
    #[test]
    fn parse_sha256_hex_takes_only_hex_digits() {
        let hex = "00ff".repeat(16);
        let mut expected = [0u8; 32];
        for pair in expected.chunks_exact_mut(2) {
            pair[1] = 0xff;
        }
        assert_eq!(parse_sha256_hex(&hex), Some(expected));
        assert_eq!(parse_sha256_hex(&hex.to_uppercase()), Some(expected));

        for bad in [
            format!("+f{}", &hex[2..]),
            format!(" f{}", &hex[2..]),
            format!("zz{}", &hex[2..]),
            hex[2..].to_string(),
            format!("{hex}00"),
        ] {
            assert_eq!(parse_sha256_hex(&bad), None, "{bad:?}");
        }
    }

    #[test]
    fn test_convert_metadata() {
        // Use the current user's uid/gid so the file appears writable regardless
        // of which user runs the test (on Unix, is_readonly checks effective user).
        #[cfg(unix)]
        let (uid, gid) = {
            let (euid, groups) = crate::model::filesystem::StdFileSystem::current_user_groups();
            (euid, *groups.first().unwrap_or(&0u32))
        };
        #[cfg(not(unix))]
        let (uid, gid) = (1000u32, 1000u32);

        let rm = RemoteMetadata {
            size: 1234,
            mtime: 1700000000,
            mode: 0o644,
            uid,
            gid,
            dir: false,
            file: true,
            link: false,
            writable: None,
        };

        let meta = RemoteFileSystem::convert_metadata(&rm, "test.txt");
        assert_eq!(meta.size, 1234);
        assert!(!meta.is_hidden);
        assert!(!meta.is_readonly);

        let meta = RemoteFileSystem::convert_metadata(&rm, ".hidden");
        assert!(meta.is_hidden);
    }

    /// The agent's `stat` reply for a file the remote user owns, under a uid
    /// the local user does not have (#2944). The mode bits alone, judged
    /// against the local user, say read-only; the agent says writable, and
    /// that is the answer that counts. (Run as root the fallback errs the
    /// other way — root writes anything — which the second half catches.)
    #[test]
    fn test_convert_metadata_trusts_remote_writability() {
        #[cfg(unix)]
        let foreign_uid = {
            let (euid, _) = crate::model::filesystem::StdFileSystem::current_user_groups();
            euid.wrapping_add(1)
        };
        #[cfg(not(unix))]
        let foreign_uid = 4242u32;
        let reply = |writable: bool| {
            serde_json::json!({
                "size": 15,
                "mtime": 1700000000,
                "mode": 0o100644,
                "uid": foreign_uid,
                "gid": 4242,
                "dir": false,
                "file": true,
                "link": false,
                "writable": writable,
            })
        };

        let rm: RemoteMetadata = serde_json::from_value(reply(true)).unwrap();
        assert!(
            !RemoteFileSystem::convert_metadata(&rm, "notes.txt").is_readonly,
            "a file the remote user can write must not be marked read-only"
        );

        let rm: RemoteMetadata = serde_json::from_value(reply(false)).unwrap();
        assert!(
            RemoteFileSystem::convert_metadata(&rm, "notes.txt").is_readonly,
            "a file the remote user cannot write must stay read-only"
        );
    }

    #[test]
    fn test_convert_dir_entry() {
        let re = RemoteDirEntry {
            name: "file.rs".to_string(),
            path: "/home/user/file.rs".to_string(),
            dir: false,
            file: true,
            link: false,
            link_dir: false,
            size: 100,
            mtime: 1700000000,
            mode: 0o644,
        };

        let entry = RemoteFileSystem::convert_dir_entry(&re);
        assert_eq!(entry.name, "file.rs");
        assert_eq!(entry.entry_type, EntryType::File);
        assert!(!entry.is_symlink());
    }
}
