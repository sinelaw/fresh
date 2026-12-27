//! Another machine's filesystem, as far as the editor can tell: this
//! computer's own files behind a remote connection's name. A file is at the
//! same path on both, so a test sees which of them the editor wrote through
//! (it must not write one machine's file as the other's).

use fresh::model::filesystem::{
    DirEntry, FileMetadata, FilePermissions, FileReader, FileSearchOptions, FileSystem, FileWriter,
    SearchMatch, StdFileSystem,
};
use fresh::services::authority::{
    Authority, Connection, Machine, RemoteAgentSpec, RemoteTransportSpec, SessionAuthoritySpec,
};
use fresh::services::env_provider::EnvProvider;
use fresh::services::workspace_trust::{TrustLevel, WorkspaceTrust};
use fresh_editor_core::model::host_path::{AsHostPath, HostPath, HostPathBuf};
use std::io;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;

pub struct RemoteFs {
    inner: StdFileSystem,
    target: String,
    connected: AtomicBool,
    retries: AtomicUsize,
}

impl RemoteFs {
    /// The machine `target` (`user@host`), connected to.
    pub fn connected(target: &str) -> Arc<Self> {
        Arc::new(Self {
            inner: StdFileSystem,
            target: target.to_string(),
            connected: AtomicBool::new(true),
            retries: AtomicUsize::new(0),
        })
    }

    /// The connection is lost.
    pub fn disconnect(&self) {
        self.connected.store(false, Ordering::Relaxed);
    }

    /// How often a lost connection was asked for again.
    pub fn retries(&self) -> usize {
        self.retries.load(Ordering::Relaxed)
    }

    /// The same connection is there again.
    pub fn reconnect(&self) {
        self.connected.store(true, Ordering::Relaxed);
    }

    /// What a lost connection answers.
    fn reached(&self) -> io::Result<()> {
        if self.is_remote_connected() {
            return Ok(());
        }
        Err(io::Error::new(
            io::ErrorKind::NotConnected,
            "connection lost",
        ))
    }
}

/// How the machine `dev@far` is reached.
pub fn far() -> SessionAuthoritySpec {
    SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
        transport: RemoteTransportSpec::Ssh {
            user: Some("dev".into()),
            host: "far".into(),
            port: None,
            identity_file: None,
            remote_path: None,
            extra_args: Vec::new(),
        },
        base_env: Vec::new(),
        window: true,
        label: None,
        command: None,
        adopt_window: None,
    })
}

/// Open the project at `root` on the machine [`far`], whose files are read
/// and written over `fs`, as a connected remote attach does. The folder is
/// trusted, so no question about it takes the keys a test sends.
pub fn open_far_window(
    editor: &mut fresh::app::Editor,
    fs: Arc<RemoteFs>,
    root: &std::path::Path,
) -> fresh_core::WindowId {
    let mut authority = Authority::local(
        Arc::new(WorkspaceTrust::permissive()),
        Arc::new(EnvProvider::inactive()),
    );
    authority.machine = Machine::Ssh {
        user: Some("dev".into()),
        host: "far".into(),
        port: None,
        extra_args: Vec::new(),
    };
    authority.filesystem = fs;
    let connection = Arc::new(Connection::plain(authority));
    let window = editor.open_remote_window(connection, root.to_path_buf(), far());
    let trust = editor.authority().workspace_trust.clone();
    trust.set_level(TrustLevel::Trusted);
    window
}

impl FileSystem for RemoteFs {
    fn style(&self) -> fresh_editor_core::model::host_path::PathStyle {
        self.inner.style()
    }
    fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.read_file(path.as_host())
    }
    fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.read_range(path.as_host(), offset, len)
    }
    fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
        self.reached()?;
        let path = path.as_path();
        self.inner.write_file(path.as_host(), data)
    }
    fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.create_file(path.as_host())
    }
    fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.create_new_file(path.as_host())
    }
    fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.create_new_private_file(path.as_host())
    }
    fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.open_file(path.as_host())
    }
    fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.open_file_for_write(path.as_host())
    }
    fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
        self.reached()?;
        let path = path.as_path();
        self.inner.open_file_for_append(path.as_host())
    }
    fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
        let path = path.as_path();
        self.inner.set_file_length(path.as_host(), len)
    }
    fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
        self.reached()?;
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
        self.reached()?;
        let path = path.as_path();
        self.inner.metadata(path.as_host())
    }
    fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
        let path = path.as_path();
        self.inner.symlink_metadata(path.as_host())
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
    fn search_file(
        &self,
        path: &HostPath,
        pattern: &str,
        opts: &FileSearchOptions,
    ) -> io::Result<Vec<SearchMatch>> {
        let path = path.as_path();
        self.inner.search_file(path.as_host(), pattern, opts)
    }
    fn sudo_write(
        &self,
        path: &HostPath,
        data: &[u8],
        mode: Option<u32>,
        owner: Option<(u32, u32)>,
    ) -> io::Result<()> {
        self.reached()?;
        let path = path.as_path();
        self.inner.sudo_write(path.as_host(), data, mode, owner)
    }
    fn walk(
        &self,
        root: &HostPath,
        opts: &fresh_editor_core::model::filesystem::WalkOptions<'_>,
        cancel: &std::sync::atomic::AtomicBool,
        on_entry: &mut dyn FnMut(fresh_editor_core::model::filesystem::WalkEntry<'_>) -> bool,
    ) -> std::io::Result<()> {
        let root = root.as_path();
        self.inner.walk(root.as_host(), opts, cancel, on_entry)
    }
    fn remote_connection_info(&self) -> Option<&str> {
        Some(&self.target)
    }
    fn is_remote_connected(&self) -> bool {
        self.connected.load(Ordering::Relaxed)
    }
    fn retry_remote_connection(&self) {
        self.retries.fetch_add(1, Ordering::Relaxed);
    }
}
