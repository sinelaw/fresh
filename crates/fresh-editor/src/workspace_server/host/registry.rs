//! The workspace registry: every workspace the user has, kept on this
//! machine under the platform data dir (`$XDG_DATA_HOME/fresh/`), never in
//! a working tree (issue #1991).
//!
//! There is no central list. A workspace *is* a file,
//! `<data_dir>/workspaces/<encoded-root>[.<stable-id>].json`, carrying its
//! identity (`stable_id`, `label`, its host's `authority_spec`, the
//! per-workspace plugin state) next to the layout its editor window had.
//! [`read_persisted_windows`] scans the directory, garbage-collects entries
//! whose directory no longer exists, and returns one [`PersistedWindow`]
//! per survivor (ids assigned by sorted canonical root for run-to-run
//! stability). Several workspaces may share a root (co-tenants), each its
//! own file under its own id.
//!
//! ## Migration
//!
//! Older builds kept a central `<data_dir>/orchestrator/windows.json`
//! (and, before that, per-cwd `<data>/orchestrator/<encoded_cwd>/
//! windows.json`). On first read, [`migrate_legacy_windows`] folds any
//! per-cwd files into a single windows.json, then
//! [`migrate_windows_json_into_workspaces`] backfills its
//! `label` / per-session plugin state into the matching per-dir
//! workspace files and retires the file to `windows.json.retired.bak`.
//! Daemon-scoped workspaces (`<data_dir>/session-workspaces/`) are folded
//! in the same way.
//!
//! ## Startup
//!
//! [`read_persisted_windows`] runs from `editor_init` before the editor
//! struct exists. The foreground window is the one whose `root` matches
//! the launch cwd ([`pick_active_window_for_cwd`]) — authoritatively,
//! regardless of which session was last used; if none matches, a clean
//! window is booted at the cwd. Every other discovered workspace comes back
//! as an inert shell (no splits/LSP) restored lazily on first dive/preview.

use crate::model::filesystem::Canonical;
use crate::services::authority::Machine;
use fresh_editor_core::model::host_path::AsHostPath;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

/// One workspace the registry keeps, as its workspace file holds it.
#[derive(Debug, Clone)]
pub(crate) struct PersistedWindow {
    /// Its identity: the file's `stable_id`, or, for a legacy file written
    /// before stable ids, one minted as it is read (`durable` false), which
    /// the window's next save writes into it.
    pub(crate) id: fresh_core::WindowId,
    /// Whether the file carries `id` (not a legacy file).
    pub(crate) durable: bool,
    pub(crate) label: String,
    pub(crate) root: PathBuf,
    /// Project this session belongs to — the canonical repo root (or
    /// arbitrary directory for non-git sessions) the user pointed the
    /// new-session form at, as the orchestrator keeps it in the plugin
    /// state. The Open dialog filters by this field so sessions for the
    /// current project surface first without an explicit toggle.
    pub(crate) project_path: Option<PathBuf>,
    /// `true` when the session shares its working tree with other sessions
    /// (or runs in-place inside a non-git directory).
    pub(crate) shared_worktree: bool,
    /// Per-session plugin state (the same map kept in
    /// `Window.plugin_state`).
    pub(crate) plugin_state: HashMap<String, HashMap<String, serde_json::Value>>,
    /// How to rebuild/reconnect this session's backend on restore (read
    /// from the workspace file's `authority_spec`). `Local` for an ordinary
    /// host session. Threaded into the window at construction so an
    /// unmaterialized background session still knows its backend (and a
    /// later save doesn't clobber it back to local).
    pub(crate) authority_spec: crate::services::authority::SessionAuthoritySpec,
    /// When this workspace was last the foreground one, from the workspace
    /// file's `last_focused_at` (Unix epoch milliseconds). `None` for files
    /// written before the field existed.
    pub(crate) last_focused_at: Option<u64>,
    /// What the workspace server keeps of it beyond the identity its
    /// window gives it (the file's `registry`).
    pub(crate) kept: Kept,
}

/// One session as the legacy `windows.json` files kept it, numbered per
/// process: read only to fold those files into the workspace files.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub(crate) struct LegacyWindow {
    pub(crate) id: u64,
    pub(crate) label: String,
    pub(crate) root: PathBuf,
    /// Project this session belongs to — the canonical repo
    /// root (or arbitrary directory for non-git sessions) the
    /// user pointed the new-session form at. `None` for legacy
    /// v1-migrated entries where the project_path wasn't
    /// recorded; the migration synthesises it from the
    /// per-cwd directory name. The Open dialog filters by this
    /// field so sessions for the current project surface first
    /// without an explicit toggle.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) project_path: Option<PathBuf>,
    /// `true` when the session shares its working tree with
    /// other sessions (or runs in-place inside a non-git
    /// directory); `false` when it has its own dedicated
    /// `git worktree add`. Defaults to `false` for v1-migrated
    /// entries (the v1 flow always created a fresh worktree).
    #[serde(default, skip_serializing_if = "is_false")]
    pub(crate) shared_worktree: bool,
    /// Per-session plugin state (the same map kept in
    /// `Window.plugin_state`). Empty plugins / empty keys are
    /// stripped on save.
    #[serde(default)]
    pub(crate) plugin_state: HashMap<String, HashMap<String, serde_json::Value>>,
    /// How to rebuild/reconnect this session's backend on restore (read
    /// from the workspace file's `authority_spec`). `Local` for an ordinary
    /// host session. Threaded into the window at construction so an
    /// unmaterialized background session still knows its backend (and a
    /// later save doesn't clobber it back to local).
    #[serde(default, skip_serializing_if = "is_local_authority_spec")]
    pub(crate) authority_spec: crate::services::authority::SessionAuthoritySpec,
    /// Durable workspace identity carried in the workspace file
    /// (`Workspace::stable_id`). `None` for legacy files that predate
    /// stable ids — the window mints one and the next save re-keys the
    /// file. Threaded into the window shell at boot so identity survives
    /// even before the shell materializes.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) stable_id: Option<fresh_core::WindowId>,
    /// When this workspace was last the foreground one, from the workspace
    /// file's `last_focused_at` (Unix epoch milliseconds). `None` for files
    /// written before the field existed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) last_focused_at: Option<u64>,
    /// What the workspace server keeps of it beyond the identity its
    /// window gives it (the file's `registry`).
    #[serde(default)]
    pub(crate) kept: Kept,
}

/// A git worktree a workspace was made on: the repository it belongs to and
/// its branch (the worktree is the workspace's root).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Worktree {
    pub repo: String,
    pub branch: String,
}

/// What the workspace server keeps of a workspace beyond the identity an
/// editor window gives it (`stable_id`, `working_dir`, `label`,
/// `authority_spec`): the `registry` object of its file.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Kept {
    /// Trusted to run its programs here (the host's trust decides too).
    #[serde(default = "yes")]
    pub trusted: bool,
    /// Its folder in the dock, `""` for the top level.
    #[serde(default)]
    pub folder: String,
    #[serde(default)]
    pub pinned: bool,
    /// When it was made and last worked in (typed into one of its files or
    /// terminals), in milliseconds since the epoch.
    #[serde(default)]
    pub created: u64,
    #[serde(default)]
    pub worked: u64,
    /// The git worktree it was made on, if it was.
    #[serde(default)]
    pub worktree: Option<Worktree>,
    /// The agents running in it when it was last written, as the commands
    /// that take each up again (`claude --continue`, …): started again when
    /// the workspace is.
    #[serde(default)]
    pub resume: Vec<String>,
}

fn yes() -> bool {
    true
}

impl Default for Kept {
    fn default() -> Self {
        Kept {
            trusted: true,
            folder: String::new(),
            pinned: false,
            created: 0,
            worked: 0,
            worktree: None,
            resume: Vec::new(),
        }
    }
}

/// The registry on a machine: the workspace files under its data dir,
/// read and written through its filesystem.
pub struct Registry {
    pub fs: crate::workspace_server::host::root::Fs,
    pub data_dir: PathBuf,
}

/// A window's plugin state, by plugin then key: the editor's
/// `getWindowState` / `setWindowState` (`Window.plugin_state`), kept in the
/// workspace's file as `session_plugin_state`.
pub type PluginState = HashMap<String, HashMap<String, serde_json::Value>>;

/// Set `key` of `plugin`'s window state to `value` (none: delete it; a
/// plugin left with no keys is dropped), as the editor's `setWindowState`
/// does and a client of the server's (`window_state.set`) does too.
pub fn set_plugin_state(
    state: &mut PluginState,
    plugin: String,
    key: String,
    value: Option<serde_json::Value>,
) {
    match value {
        Some(v) => {
            state.entry(plugin).or_default().insert(key, v);
        }
        None => {
            if let Some(map) = state.get_mut(&plugin) {
                map.remove(&key);
                if map.is_empty() {
                    state.remove(&plugin);
                }
            }
        }
    }
}

/// The window plugin state in a workspace file's JSON object.
fn plugin_state_in(
    o: &serde_json::Map<String, serde_json::Value>,
) -> serde_json::Result<PluginState> {
    match o.get("session_plugin_state") {
        Some(v) => serde_json::from_value(v.clone()),
        None => Ok(PluginState::new()),
    }
}

/// One workspace file is read, changed and written at a time in this
/// process: the server's registry keys and an editor window's layout share
/// the file.
static FILES: std::sync::Mutex<()> = std::sync::Mutex::new(());

/// Change the JSON object in the file at `path` (none yet, or not an
/// object: an empty one) with `edit`, and write it back atomically (a
/// temporary file renamed over it), readable by its owner only.
pub(crate) fn update_file(
    fs: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    path: &Path,
    edit: impl FnOnce(&mut serde_json::Map<String, serde_json::Value>),
) -> std::io::Result<()> {
    let _one = FILES.lock().unwrap_or_else(|e| e.into_inner());
    let mut object = match fs.read_file(path.as_host()) {
        Ok(bytes) => match serde_json::from_slice(&bytes) {
            Ok(serde_json::Value::Object(o)) => o,
            _ => serde_json::Map::new(),
        },
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => serde_json::Map::new(),
        Err(e) => return Err(e),
    };
    edit(&mut object);
    if let Some(dir) = path.parent() {
        fs.create_dir_all(dir.as_host())?;
    }
    let bytes = serde_json::to_vec_pretty(&object)?;
    // Owner-only before a byte is written: a workspace's terminal records
    // may carry secrets (OSC 7577), which other users must not read.
    let tmp = path.with_extension("json.tmp");
    let mut file = fs.create_file(tmp.as_host())?;
    fs.set_permissions(
        tmp.as_host(),
        &crate::model::filesystem::FilePermissions::from_mode(0o600),
    )?;
    std::io::Write::write_all(&mut file, &bytes)?;
    file.sync_all()?;
    drop(file);
    fs.rename(tmp.as_host(), path.as_host())
}

/// A workspace as the server writes it into its file.
pub struct Record<'a> {
    pub stable_id: &'a fresh_core::WindowId,
    pub root: &'a Path,
    pub name: Option<&'a str>,
    pub host: &'a crate::services::authority::SessionAuthoritySpec,
    pub kept: &'a Kept,
}

impl Registry {
    /// The registry under `data_dir` on `fs`.
    pub fn at(fs: crate::workspace_server::host::root::Fs, data_dir: PathBuf) -> Self {
        Registry { fs, data_dir }
    }

    /// Every workspace kept, or only those at `root` (the files named for
    /// it, so the cost does not grow with the registry), as
    /// [`read_persisted_windows`] finds them.
    pub(crate) fn read(&self, root: Option<&Path>) -> Vec<PersistedWindow> {
        let scope = match root {
            Some(_) => WorkspaceScope::LaunchDir,
            None => WorkspaceScope::All,
        };
        let at = root.unwrap_or(&self.data_dir);
        read_persisted_windows(self.fs.as_ref(), &self.data_dir, at, scope)
            .map(|e| e.windows)
            .unwrap_or_default()
    }

    /// The file of the workspace `stable_id` at `root`.
    pub fn file(&self, root: &Path, stable_id: &fresh_core::WindowId) -> PathBuf {
        crate::workspace::workspace_path_in(&workspaces_dir(&self.data_dir), root, stable_id)
    }

    /// Write what the server keeps of a workspace into its file, leaving
    /// its window's layout as it is.
    pub fn write(&self, r: &Record) -> anyhow::Result<()> {
        let path = self.file(r.root, r.stable_id);
        update_file(self.fs.as_ref(), &path, |o| {
            use serde_json::Value;
            o.insert(
                "working_dir".into(),
                Value::String(r.root.to_string_lossy().into()),
            );
            o.insert("stable_id".into(), Value::String(r.stable_id.to_string()));
            match r.name {
                Some(n) => o.insert("label".into(), Value::String(n.into())),
                None => o.remove("label"),
            };
            match r.host {
                crate::services::authority::SessionAuthoritySpec::Local => {
                    o.remove("authority_spec")
                }
                h => o.insert(
                    "authority_spec".into(),
                    serde_json::to_value(h).unwrap_or(Value::Null),
                ),
            };
            o.insert(
                "registry".into(),
                serde_json::to_value(r.kept).unwrap_or(Value::Null),
            );
            o.entry("saved_at").or_insert_with(|| {
                Value::from(crate::workspace_server::host::orchestrator::now_ms() / 1000)
            });
        })
        .map_err(|e| anyhow::anyhow!("{}: not saved: {e}", path.display()))
    }

    /// Write the server's state of a workspace (`kept`) into its file, when
    /// it has one, leaving the rest (its name, its window's layout) as it
    /// is: what the server learns as it runs, written without writing over
    /// what a client of it changed.
    pub fn write_kept(
        &self,
        root: &Path,
        stable_id: &fresh_core::WindowId,
        kept: &Kept,
    ) -> anyhow::Result<()> {
        let path = self.file(root, stable_id);
        if !self.fs.exists(path.as_host()) {
            return Ok(());
        }
        update_file(self.fs.as_ref(), &path, |o| {
            o.insert(
                "registry".into(),
                serde_json::to_value(kept).unwrap_or(serde_json::Value::Null),
            );
        })
        .map_err(|e| anyhow::anyhow!("{}: not saved: {e}", path.display()))
    }

    /// The window plugin state kept for the workspace `stable_id` at
    /// `root` (what an editor window on it reads when it starts and writes
    /// as it saves): none kept yet is none.
    pub fn plugin_state(
        &self,
        root: &Path,
        stable_id: &fresh_core::WindowId,
    ) -> anyhow::Result<PluginState> {
        let path = self.file(root, stable_id);
        let _one = FILES.lock().unwrap_or_else(|e| e.into_inner());
        let object = match self.fs.read_file(path.as_host()) {
            Ok(bytes) => match serde_json::from_slice(&bytes) {
                Ok(serde_json::Value::Object(o)) => o,
                _ => anyhow::bail!("{}: not a workspace file", path.display()),
            },
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(PluginState::new()),
            Err(e) => anyhow::bail!("{}: {e}", path.display()),
        };
        plugin_state_in(&object)
            .map_err(|e| anyhow::anyhow!("{}: session_plugin_state: {e}", path.display()))
    }

    /// Set `key` of `plugin`'s window state for the workspace `stable_id`
    /// at `root` ([`set_plugin_state`]), in its file, leaving the rest of
    /// it as it is. A workspace with no file yet is not kept: refused.
    pub fn set_plugin_state(
        &self,
        root: &Path,
        stable_id: &fresh_core::WindowId,
        plugin: String,
        key: String,
        value: Option<serde_json::Value>,
    ) -> anyhow::Result<()> {
        let path = self.file(root, stable_id);
        if !self.fs.exists(path.as_host()) {
            anyhow::bail!("{}: the workspace is not kept", path.display());
        }
        let mut unreadable = None;
        update_file(self.fs.as_ref(), &path, |o| {
            let mut state = match plugin_state_in(o) {
                Ok(state) => state,
                Err(e) => {
                    unreadable = Some(e);
                    return;
                }
            };
            set_plugin_state(&mut state, plugin, key, value);
            if state.is_empty() {
                o.remove("session_plugin_state");
            } else {
                o.insert(
                    "session_plugin_state".into(),
                    serde_json::to_value(state).unwrap_or(serde_json::Value::Null),
                );
            }
        })
        .map_err(|e| anyhow::anyhow!("{}: not saved: {e}", path.display()))?;
        match unreadable {
            Some(e) => Err(anyhow::anyhow!(
                "{}: session_plugin_state: {e}",
                path.display()
            )),
            None => Ok(()),
        }
    }

    /// Forget every workspace at `root`: their files go, legacy ones too.
    pub fn remove_root(&self, root: &Path) -> anyhow::Result<()> {
        let _one = FILES.lock().unwrap_or_else(|e| e.into_inner());
        crate::workspace::Workspace::delete_in(&workspaces_dir(&self.data_dir), root)
            .map_err(|e| anyhow::anyhow!("{}: not forgotten: {e}", root.display()))
    }

    /// Forget the workspace `stable_id` at `root`: its file goes.
    pub fn remove(&self, root: &Path, stable_id: &fresh_core::WindowId) {
        let path = self.file(root, stable_id);
        let _one = FILES.lock().unwrap_or_else(|e| e.into_inner());
        match self.fs.remove_file(path.as_host()) {
            Ok(()) => {}
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => tracing::warn!("{}: not removed: {e}", path.display()),
        }
    }

    /// The dock's own file: its folders and the machines declared.
    fn dock_file(&self) -> PathBuf {
        self.data_dir.join("workspace-server").join("dock.json")
    }

    /// The dock as kept: none kept yet is an empty one. One that can't be
    /// read or understood is an error, never taken for an empty one (the
    /// next write would replace it).
    pub fn dock<T: serde::de::DeserializeOwned + Default>(&self) -> anyhow::Result<T> {
        let path = self.dock_file();
        match self.fs.read_file(path.as_host()) {
            Ok(b) => serde_json::from_slice(&b)
                .map_err(|e| anyhow::anyhow!("{}: not a dock: {e}", path.display())),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(T::default()),
            Err(e) => Err(anyhow::anyhow!("{}: {e}", path.display())),
        }
    }

    /// Write the dock down.
    pub fn write_dock<T: Serialize>(&self, dock: &T) {
        let path = self.dock_file();
        let value = match serde_json::to_value(dock) {
            Ok(serde_json::Value::Object(o)) => o,
            _ => return,
        };
        if let Err(e) = update_file(self.fs.as_ref(), &path, |o| *o = value) {
            tracing::warn!("{}: not saved: {e}", path.display());
        }
    }
}

fn is_local_authority_spec(spec: &crate::services::authority::SessionAuthoritySpec) -> bool {
    matches!(
        spec,
        crate::services::authority::SessionAuthoritySpec::Local
    )
}

fn is_false(b: &bool) -> bool {
    !b
}

/// The workspaces the registry keeps, as a read found them.
#[derive(Debug, Clone)]
pub(crate) struct PersistedWindows {
    pub(crate) windows: Vec<PersistedWindow>,
}

/// Top-level shape of the legacy `windows.json`.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub(crate) struct LegacyWindows {
    /// Schema version. `1` (or missing) = legacy per-cwd file
    /// without `project_path` / `shared_worktree`. `2` = global
    /// store with both fields populated. The loader handles
    /// either shape; the writer always emits `2`.
    #[serde(default = "default_version")]
    pub(crate) version: u32,
    /// Last active session id at quit time. The loader makes
    /// this session the active one again. If missing or
    /// dangling, falls back to the base session.
    pub(crate) active: u64,
    /// `next_window_id` at quit time — preserved so newly
    /// created sessions after restart don't collide with ids
    /// the user might still see in plugin state.
    pub(crate) next_id: u64,
    pub(crate) windows: Vec<LegacyWindow>,
}

fn default_version() -> u32 {
    1
}

const CURRENT_VERSION: u32 = 2;

/// Which persisted workspaces a read takes in.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum WorkspaceScope {
    /// Every workspace in the registry — what the Orchestrator lists.
    All,
    /// Only the workspaces rooted at the launch directory: what an ordinary
    /// launch restores. Only files whose name says they belong to that root
    /// are opened, so its cost does not grow with the registry.
    LaunchDir,
}

/// Read the global `windows.json` and return the parsed
/// envelope. Returns `None` when the file doesn't exist or
/// fails to parse — those are not error cases at the editor
/// level (a missing or corrupted file just means "no persisted
/// state").
///
/// Migrates v1 (per-cwd) files into the global store on first
/// load and renames each to `.migrated.bak`. `working_dir` is the
/// directory [`WorkspaceScope::LaunchDir`] limits the read to; it
/// plays no part in where the files live (that is global).
///
/// Pure file IO + JSON parse. Used by the editor factory to
/// decide how to build the initial windows map before any
/// `Editor` instance exists.
pub(crate) fn read_persisted_windows(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
    working_dir: &Path,
    scope: WorkspaceScope,
) -> Option<PersistedWindows> {
    // Legacy v1 (per-cwd) → windows.json, if any survive. windows.json
    // is itself legacy now; the next step folds it into the per-dir
    // workspace files and retires it.
    let global_p = global_windows_path(data_dir);
    if !filesystem.exists(global_p.as_host()) {
        migrate_legacy_windows(filesystem, data_dir);
    }
    migrate_windows_json_into_workspaces(filesystem, data_dir);
    // Daemon-scoped workspaces predate the one-set model; fold them in before
    // discovery so they show up in the dock like any other workspace.
    migrate_session_workspaces_into_store(filesystem, data_dir);

    // The workspace cache is the session registry now: sessions discovered
    // from disk, keyed by durable identity. A directory may host several
    // co-tenant workspaces (a tab extracted into its own window over the same
    // project), so discovery yields one window per `stable_id`, not one per
    // directory. GC dead entries and build a window per survivor.
    let only_root = match scope {
        WorkspaceScope::All => None,
        WorkspaceScope::LaunchDir => Some(working_dir),
    };
    let windows = discover_sessions(filesystem, data_dir, only_root);
    if windows.is_empty() {
        return None;
    }
    // Which one is foregrounded is decided downstream by the launch cwd
    // (`pick_active_window_for_cwd`).
    Some(PersistedWindows { windows })
}

fn workspaces_dir(data_dir: &Path) -> PathBuf {
    data_dir.join("workspaces")
}

/// Per-dir workspace file path for `root` under `data_dir` — mirrors
/// `crate::workspace::get_workspace_path` but honours the passed data
/// dir rather than the process-global one.
fn workspace_file_for(data_dir: &Path, root: &Path) -> PathBuf {
    let filename = format!(
        "{}.json",
        crate::workspace::encode_path_for_filename(&canonical_key(root))
    );
    workspaces_dir(data_dir).join(filename)
}

fn basename_label(root: &Path) -> String {
    root.file_name()
        .and_then(|s| s.to_str())
        .map(|s| s.to_string())
        .unwrap_or_else(|| root.to_string_lossy().into_owned())
}

/// One session per existing directory: scan the workspace-file cache,
/// garbage-collect entries whose directory no longer exists, and return
/// one `PersistedWindow` per survivor. Ids are assigned by sorted
/// canonical root so they stay stable across runs for a stable dir set.
///
/// `only_root` limits the scan to the workspaces of one directory: files are
/// picked by name (`<encoded-root>.json` / `<encoded-root>.<id>.json`, as
/// `workspace::candidate_files_for_root` does) before any is read, and a
/// name that merely shares the prefix is dropped once its `working_dir` is
/// known.
fn discover_sessions(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
    only_root: Option<&Path>,
) -> Vec<PersistedWindow> {
    type SessionState = HashMap<String, HashMap<String, serde_json::Value>>;
    let dir = workspaces_dir(data_dir);
    tracing::debug!(dir = %dir.display(), "discover_sessions: read_dir");
    let entries = match filesystem.read_dir(dir.as_host()) {
        Ok(e) => e,
        Err(_) => return Vec::new(),
    };
    tracing::debug!(
        count = entries.len(),
        "discover_sessions: read_dir returned"
    );
    struct Candidate {
        root: PathBuf,
        label: String,
        plugin_state: SessionState,
        authority_spec: crate::services::authority::SessionAuthoritySpec,
        stable_id: Option<fresh_core::WindowId>,
        saved_at: u64,
        last_focused_at: Option<u64>,
        kept: Kept,
    }
    let only_root = only_root.map(|root| {
        let key = canonical_key(root);
        let encoded = crate::workspace::encode_path_for_filename(&key);
        (key, format!("{encoded}.json"), format!("{encoded}."))
    });
    let mut found: Vec<Candidate> = Vec::new();
    for entry in entries {
        let p = &entry.path;
        // Only real workspace files. A torn `*.json.tmp` write or a
        // `*.retired.bak` already fails the `.json` suffix test.
        if !entry.name.ends_with(".json") {
            continue;
        }
        if let Some((_, legacy_name, id_prefix)) = &only_root {
            if entry.name != *legacy_name && !entry.name.starts_with(id_prefix.as_str()) {
                continue;
            }
        }
        let Ok(bytes) = filesystem.read_file(p) else {
            continue;
        };
        let Ok(val) = serde_json::from_slice::<serde_json::Value>(&bytes) else {
            continue;
        };
        let Some(root) = val.get("working_dir").and_then(|v| v.as_str()) else {
            continue;
        };
        let root = PathBuf::from(root);
        if let Some((key, _, _)) = &only_root {
            if canonical_key(&root) != *key {
                continue;
            }
        }
        // The session's backend spec (how to reconnect on restore). Absent /
        // unparseable → `Local`, so a malformed entry degrades safely. Read
        // *before* the GC check: a remote session's `root` lives on the
        // remote host, so it can't be validated against the local filesystem.
        let authority_spec: crate::services::authority::SessionAuthoritySpec = val
            .get("authority_spec")
            .and_then(|v| serde_json::from_value(v.clone()).ok())
            .unwrap_or_default();
        // GC only local sessions, and only on a *definitive* answer that the
        // root is unusable: `NotFound` (the directory is gone) or `Ok(false)`
        // (the path was replaced by a non-dir). Drop the stale cache file then
        // — best-effort, a failed delete just leaves a harmless file to retry
        // next boot. Any *other* `Err` (permission, IO, an unreachable
        // remote/unmounted FS) is ambiguous but recoverable, so keep the file
        // rather than irreversibly losing the session.
        //
        // Remote sessions (SSH / kube) are *never* GC'd against the local
        // filesystem: their `root` is a path on the remote host that the local
        // `filesystem` here can't see, so `is_dir` would answer `Ok(false)`
        // and silently delete every remote session's workspace file on the
        // next boot — the session would vanish from the Orchestrator dock
        // after a restart. Whether the remote dir still exists is only knowable
        // after reconnecting, so we keep the entry and let restore decide.
        if !authority_spec.is_remote() {
            match filesystem.is_dir(root.as_host()) {
                Ok(true) => {}
                Ok(false) => {
                    let _ = filesystem.remove_file(p).ok();
                    continue;
                }
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                    let _ = filesystem.remove_file(p).ok();
                    continue;
                }
                Err(_) => continue,
            }
        }
        let label = val
            .get("label")
            .and_then(|v| v.as_str())
            .map(|s| s.to_string())
            .unwrap_or_else(|| basename_label(&root));
        let plugin_state: SessionState = val
            .get("session_plugin_state")
            .and_then(|v| serde_json::from_value(v.clone()).ok())
            .unwrap_or_default();
        found.push(Candidate {
            root,
            label,
            plugin_state,
            authority_spec,
            stable_id: val
                .get("stable_id")
                .and_then(|v| v.as_str())
                .map(fresh_core::WindowId::from_string),
            saved_at: val.get("saved_at").and_then(|v| v.as_u64()).unwrap_or(0),
            last_focused_at: val.get("last_focused_at").and_then(|v| v.as_u64()),
            kept: val
                .get("registry")
                .and_then(|v| serde_json::from_value(v.clone()).ok())
                .unwrap_or_default(),
        });
    }
    // Workspace identity is the durable `stable_id`, not the directory: several
    // workspaces may co-tenant one root (a tab extracted into its own window
    // over the same project), each its own on-disk `<root>.<id>.json`. So dedup
    // by `stable_id` — each id is one session — with two files sharing an id
    // (a mid-rekey window) resolved to the freshest. Id-less *legacy* files map
    // to their root instead; a legacy file is the pre-migration copy a window
    // adopts and re-keys, so it is suppressed once ANY id-keyed file claims the
    // same root, while an un-migrated root keeps its single legacy session.
    let mut by_id: std::collections::BTreeMap<fresh_core::WindowId, Candidate> =
        std::collections::BTreeMap::new();
    let mut legacy_by_root: std::collections::BTreeMap<PathBuf, Candidate> =
        std::collections::BTreeMap::new();
    let mut roots_with_id: std::collections::HashSet<PathBuf> = std::collections::HashSet::new();
    for c in found {
        match c.stable_id.clone() {
            Some(id) => {
                roots_with_id.insert(canonical_key(&c.root));
                match by_id.get(&id) {
                    Some(cur) if cur.saved_at >= c.saved_at => {
                        tracing::info!(
                            root = %c.root.display(),
                            "discover_sessions: skipping stale same-id duplicate"
                        );
                    }
                    _ => {
                        by_id.insert(id, c);
                    }
                }
            }
            None => {
                let key = canonical_key(&c.root);
                match legacy_by_root.get(&key) {
                    Some(cur) if cur.saved_at >= c.saved_at => {}
                    _ => {
                        legacy_by_root.insert(key, c);
                    }
                }
            }
        }
    }
    // Emit id-bearing sessions plus legacy sessions whose root has not been
    // migrated. Sort by (canonical root, stable id) so the order is stable
    // across boots and co-tenants stay grouped by their shared root.
    let mut sessions: Vec<Candidate> = by_id
        .into_values()
        .chain(
            legacy_by_root
                .into_iter()
                .filter(|(root, _)| !roots_with_id.contains(root))
                .map(|(_, c)| c),
        )
        .collect();
    sessions.sort_by(|a, b| {
        canonical_key(&a.root)
            .cmp(&canonical_key(&b.root))
            .then_with(|| a.stable_id.cmp(&b.stable_id))
    });
    sessions
        .into_iter()
        .map(|c| {
            let (project_path, shared_worktree) = read_orch_session_meta(&c.plugin_state);
            PersistedWindow {
                durable: c.stable_id.is_some(),
                id: c.stable_id.unwrap_or_else(fresh_core::WindowId::generate),
                label: c.label,
                root: c.root,
                project_path,
                shared_worktree,
                authority_spec: c.authority_spec,
                plugin_state: c.plugin_state,
                last_focused_at: c.last_focused_at,
                kept: c.kept,
            }
        })
        .collect()
}

/// Fold legacy `windows.json` session metadata (label + per-session
/// plugin state) into the per-dir workspace files, then retire the
/// file. After this the workspace cache is the sole registry. Only
/// existing workspace files are backfilled; entries with no workspace
/// file are dropped (they carried no buffer content to restore). No-op
/// once `windows.json` is gone.
fn migrate_windows_json_into_workspaces(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
) {
    let global_p = global_windows_path(data_dir);
    if !filesystem.exists(global_p.as_host()) {
        return;
    }
    let Ok(bytes) = filesystem.read_file(global_p.as_host()) else {
        return;
    };
    let Ok(env) = serde_json::from_slice::<LegacyWindows>(&bytes) else {
        return; // leave an unparseable file in place rather than lose it
    };
    for w in &env.windows {
        let ws_path = workspace_file_for(data_dir, &w.root);
        if !filesystem.exists(ws_path.as_host()) {
            continue;
        }
        let Ok(wbytes) = filesystem.read_file(ws_path.as_host()) else {
            continue;
        };
        let Ok(mut val) = serde_json::from_slice::<serde_json::Value>(&wbytes) else {
            continue;
        };
        if let Some(obj) = val.as_object_mut() {
            obj.entry("label")
                .or_insert_with(|| serde_json::Value::String(w.label.clone()));
            if !obj.contains_key("session_plugin_state") && !w.plugin_state.is_empty() {
                if let Ok(ps) = serde_json::to_value(&w.plugin_state) {
                    obj.insert("session_plugin_state".into(), ps);
                }
            }
        }
        if let Ok(out) = serde_json::to_vec_pretty(&val) {
            // Best-effort backfill: on failure the workspace keeps its pre-migration content.
            let _ = filesystem.write_file(ws_path.as_host(), &out).ok();
        }
    }
    // Retire windows.json (keep a .bak so a downgrade isn't one-way).
    let bak = global_p.with_extension("json.retired.bak");
    if filesystem
        .rename(global_p.as_host(), bak.as_host())
        .is_err()
    {
        // Best-effort: if delete also fails the file stays and migration reruns (idempotent).
        let _ = filesystem.remove_file(global_p.as_host()).ok();
    }
}

/// Fold pre-migration daemon-scoped workspaces into the one workspace store.
///
/// A named daemon used to persist *all* of its windows into a single
/// `session-workspaces/<daemon>.json`, keyed on the daemon's name. That store
/// could not represent more than one window (each overwrote the last) and
/// nothing here ever scanned it, so those layouts were invisible to the dock
/// and unreachable from any other invocation. Workspaces are now one set,
/// shared by direct mode and every daemon, so each surviving legacy snapshot is
/// re-keyed as an ordinary workspace: its recorded `working_dir` plus a minted
/// `stable_id` if it predates durable identities.
///
/// Two named daemons that each held a layout over the same root migrate into
/// two co-tenant workspaces over that root — which the per-window store already
/// supports — so neither user's layout is dropped.
///
/// Idempotent and best-effort: the legacy directory is renamed aside once every
/// file in it has been converted, and anything that fails to convert is left
/// alone for the next boot to retry rather than deleted.
fn migrate_session_workspaces_into_store(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
) {
    let legacy_dir = data_dir.join("session-workspaces");
    let Ok(entries) = filesystem.read_dir(legacy_dir.as_host()) else {
        return;
    };
    let mut all_converted = true;
    for entry in entries {
        if !entry.name.ends_with(".json") {
            continue;
        }
        let Ok(bytes) = filesystem.read_file(&entry.path) else {
            all_converted = false;
            continue;
        };
        let Ok(mut val) = serde_json::from_slice::<serde_json::Value>(&bytes) else {
            // Unparseable: leave it rather than silently lose a layout.
            all_converted = false;
            continue;
        };
        let Some(root) = val
            .get("working_dir")
            .and_then(|v| v.as_str())
            .map(PathBuf::from)
        else {
            all_converted = false;
            continue;
        };
        // Mint an identity for snapshots written before durable ids, so the
        // file lands under the id-keyed name the per-window store uses.
        let stable_id = match val.get("stable_id").and_then(|v| v.as_str()) {
            Some(id) if !id.is_empty() => fresh_core::WindowId::from_string(id),
            _ => {
                let id = crate::workspace::generate_stable_id();
                if let Some(obj) = val.as_object_mut() {
                    obj.insert(
                        "stable_id".into(),
                        serde_json::Value::String(id.to_string()),
                    );
                }
                id
            }
        };
        let dest = workspaces_dir(data_dir).join(format!(
            "{}.{}.json",
            crate::workspace::encode_path_for_filename(&canonical_key(&root)),
            stable_id
        ));
        // Never clobber a live workspace: the per-window store is authoritative
        // wherever both describe the same identity.
        if filesystem.exists(dest.as_host()) {
            continue;
        }
        let Ok(out) = serde_json::to_vec_pretty(&val) else {
            all_converted = false;
            continue;
        };
        if filesystem.write_file(dest.as_host(), &out).is_err() {
            all_converted = false;
            continue;
        }
        tracing::info!(
            "Migrated daemon-scoped workspace {:?} into the shared store as {:?}",
            entry.path,
            dest
        );
    }
    if !all_converted {
        return;
    }
    // Retire the legacy directory (keep it as a .bak so a downgrade isn't
    // one-way). A failure just leaves it for the next boot — the conversion
    // above skips anything already present, so rerunning is harmless.
    let bak = legacy_dir.with_extension("retired.bak");
    if filesystem.exists(bak.as_host()) {
        return;
    }
    let _ = filesystem.rename(legacy_dir.as_host(), bak.as_host()).ok();
}

/// Pick which persisted session to bring up at boot, scoped to the
/// editor's launch cwd.
///
/// The rule the user expects: re-opening the editor in a project
/// should reopen the session they last used **in that project** —
/// but never a session from a *different* project (that cross-project
/// bleed is what made one day's work leak into the next). So we only
/// ever consider windows that belong to `cwd`:
///
///   1. Pick the most-recently-*created* window belonging to `cwd`
///      (the greatest id: an id names the time it was minted), one whose
///      file has its id before one the registry minted an id for as it
///      read it.
///   2. Else `None` — the caller boots a clean base window at `cwd`.
///
/// A window "belongs to" `cwd` when its **`root`** — the directory the
/// window actually opens in — equals `cwd` after canonicalization. We
/// match on `root`, NOT `project_path`: an orchestrator worktree session
/// carries `project_path == <parent project>` but `root == <worktree>`,
/// so matching on `project_path` would resurrect a worktree-rooted window
/// when the user launched in the project dir (issue #2056). `project_path`
/// stays purely as orchestrator-dialog grouping metadata. The previous
/// base window is eligible too — if it was the user's last-used window in
/// this cwd, reopening it is just a clean editor at the cwd.
///
/// `cwd` is a folder of `machine`. The same path on another is another
/// folder, so its workspace is no candidate: its window could open none of
/// the files here (#4090). It stays listed.
pub(crate) fn pick_active_window_for_cwd<'a>(
    env: Option<&'a PersistedWindows>,
    cwd: &Path,
    machine: &Machine,
) -> Option<&'a PersistedWindow> {
    env?.windows
        .iter()
        .filter(|w| w.authority_spec.host().machine() == *machine)
        .filter(|w| window_matches_cwd(w, cwd))
        .max_by_key(|w| (w.durable, &w.id))
}

/// The directory of the workspace focused most recently, anywhere in the
/// registry: where a bare `fresh` opens with `open_last_workspace` on. Only a
/// local workspace whose directory still exists qualifies; `None` when there
/// is none (a first run, or files that predate `last_focused_at`), and the
/// launch stays in the current directory.
///
/// Reads the whole registry, so it is asked only when the setting is on.
pub(crate) fn last_used_workspace_root(env: PersistedWindows) -> Option<PathBuf> {
    env.windows
        .into_iter()
        .filter(|w| w.last_focused_at.is_some() && is_local_authority_spec(&w.authority_spec))
        .filter(|w| w.root.is_dir())
        .max_by_key(|w| w.last_focused_at)
        .map(|w| w.root)
}

fn window_matches_cwd(w: &PersistedWindow, cwd: &Path) -> bool {
    paths_equal(&w.root, cwd)
}

fn paths_equal(a: &Path, b: &Path) -> bool {
    canonical_key(a) == canonical_key(b)
}

/// Canonicalized identity for a session root. Sessions are
/// identified by directory (one session per dir), so every root
/// comparison and dedup goes through this: it resolves symlinks
/// and normalizes trailing slashes so `/repos/inty` and
/// `/repos/inty/` (and a symlinked tmpdir vs its real path) map to
/// the same session.
pub(crate) fn canonical_key(path: &Path) -> PathBuf {
    path.canonical().unwrap_or_else(|_| path.to_path_buf())
}

/// Scan `<data>/orchestrator/*/windows.json` for legacy v1
/// per-cwd files. Fold every session into one v2 envelope, with
/// `project_path` derived by reverse-decoding the slug
/// directory name back into the original cwd path. Write the
/// global file, then rename each legacy file to
/// `windows.json.migrated.bak` so a downgrade isn't a one-way
/// trip.
///
/// Conflicts: two cwd-keyed files with the same session id
/// collide rarely (sessions are interactively created and ids
/// monotonic per-store), but if they do the file with the more
/// recent mtime wins; the loser's id is re-numbered to
/// `next_id` of the winning envelope.
fn migrate_legacy_windows(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
) {
    let orch_root = data_dir.join("orchestrator");
    if !filesystem.exists(orch_root.as_host()) {
        return;
    }
    let entries = match filesystem.read_dir(orch_root.as_host()) {
        Ok(es) => es,
        Err(_) => return,
    };
    let mut merged_windows: Vec<LegacyWindow> = Vec::new();
    let mut merged_active: u64 = 1;
    let mut merged_next_id: u64 = 2;
    let mut used_ids: std::collections::HashSet<u64> = std::collections::HashSet::new();
    let mut legacy_to_rename: Vec<PathBuf> = Vec::new();

    for entry in entries {
        let dir = entry.path;
        if !filesystem.is_dir(&dir).unwrap_or(false) {
            continue;
        }
        // Only look at directories that look like slug-encoded
        // paths (i.e. not the `state/` plugin dir, which lives
        // alongside but isn't a per-cwd bucket).
        let dir_name = match filesystem.at(&dir).file_name().and_then(|s| s.to_str()) {
            Some(n) => n.to_string(),
            None => continue,
        };
        if dir_name == "state" {
            continue;
        }
        let legacy_p = filesystem
            .at(&dir)
            .join_name(std::ffi::OsStr::new("windows.json"));
        if !filesystem.exists(&legacy_p) {
            continue;
        }
        let bytes = match filesystem.read_file(&legacy_p) {
            Ok(b) => b,
            Err(_) => continue,
        };
        let env = match serde_json::from_slice::<LegacyWindows>(&bytes) {
            Ok(e) => e,
            Err(_) => continue,
        };
        // **A directory name that does not decode leaves `project_path`
        // unset, rather than storing the filename as if it were one.**
        //
        // `decode_filename_to_path` declines a name the encoder had to fold to
        // fit `NAME_MAX` — the head plus a digest is not a path, and the deep
        // orchestrator roots this migration walks are exactly where folding
        // happens. The old `unwrap_or_else` would have written
        // `…deep-directory-six~18289b17dcb27c00` into every migrated window as
        // a relative path naming nothing, and unlike a display fallback that
        // value is *persisted*. Left unset, the window still migrates and
        // whoever needs a project path resolves it the way it is resolved for
        // any entry that never carried one.
        let project_path = crate::workspace::decode_filename_to_path(&dir_name);

        let mut local_renum: HashMap<u64, u64> = HashMap::new();
        for mut w in env.windows.into_iter() {
            // Default project_path to the decoded cwd unless
            // the entry already carries one (a partial migration
            // re-running on the same data).
            if w.project_path.is_none() {
                w.project_path = project_path.clone();
            }
            if used_ids.contains(&w.id) {
                let new_id = merged_next_id;
                local_renum.insert(w.id, new_id);
                merged_next_id = merged_next_id.saturating_add(1);
                used_ids.insert(new_id);
                w.id = new_id;
            } else {
                used_ids.insert(w.id);
                merged_next_id = merged_next_id.max(w.id.saturating_add(1));
            }
            merged_windows.push(w);
        }
        // Most-recently-modified per-cwd file decides which
        // session id becomes "active" in the merged store.
        // Stat the file; if we can't, the last file scanned
        // wins by virtue of being last.
        let active_id = local_renum.get(&env.active).copied().unwrap_or(env.active);
        merged_active = active_id;
        legacy_to_rename.push((legacy_p).into_path_buf());
    }

    if merged_windows.is_empty() {
        return;
    }
    merged_windows.sort_by_key(|w| w.id);
    let envelope = LegacyWindows {
        version: CURRENT_VERSION,
        active: merged_active,
        next_id: merged_next_id,
        windows: merged_windows,
    };
    let global_p = global_windows_path(data_dir);
    if let Err(e) = filesystem.create_dir_all(orch_root.as_host()) {
        tracing::warn!("orchestrator migration: failed to create {orch_root:?}: {e}");
        return;
    }
    let bytes = match serde_json::to_vec_pretty(&envelope) {
        Ok(b) => b,
        Err(e) => {
            tracing::warn!("orchestrator migration: failed to serialise envelope: {e}");
            return;
        }
    };
    if let Err(e) = filesystem.write_file(global_p.as_host(), &bytes) {
        tracing::warn!("orchestrator migration: failed to write {global_p:?}: {e}");
        return;
    }
    for legacy_p in legacy_to_rename {
        let backup = legacy_p.with_extension("json.migrated.bak");
        if let Err(e) = filesystem.rename(legacy_p.as_host(), backup.as_host()) {
            tracing::warn!(
                "orchestrator migration: failed to rename {legacy_p:?} → {backup:?}: {e}"
            );
        }
    }
    tracing::info!(
        "orchestrator persistence: migrated {} sessions from legacy per-cwd layout into {:?}",
        envelope.windows.len(),
        global_p
    );
}

/// Global orchestrator state location under the platform data
/// dir. v2 stores everything in one tree regardless of the
/// editor's cwd; see issue #1991 for why this is no longer
/// rooted at `<working_dir>/.fresh`.
fn orchestrator_dir(data_dir: &Path) -> PathBuf {
    data_dir.join("orchestrator")
}

fn global_windows_path(data_dir: &Path) -> PathBuf {
    orchestrator_dir(data_dir).join("windows.json")
}
/// Pull `project_path` (PathBuf) and `shared_worktree` (bool)
/// out of a session's per-plugin state, if the orchestrator
/// plugin has set them via `setWindowState`. Both keys live
/// under the `"orchestrator"` plugin slot; the keys are
/// `"project_path"` and `"shared_worktree"`.
fn read_orch_session_meta(
    plugin_state: &HashMap<String, HashMap<String, serde_json::Value>>,
) -> (Option<PathBuf>, bool) {
    let slot = plugin_state.get("orchestrator");
    let project_path = slot
        .and_then(|m| m.get("project_path"))
        .and_then(|v| v.as_str())
        .map(PathBuf::from);
    let shared_worktree = slot
        .and_then(|m| m.get("shared_worktree"))
        .and_then(|v| v.as_bool())
        .unwrap_or(false);
    (project_path, shared_worktree)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::Canonical;

    fn make_window(id: &str, root: &str, project_path: Option<&str>) -> PersistedWindow {
        PersistedWindow {
            id: fresh_core::WindowId::from_string(id),
            durable: true,
            label: String::new(),
            root: PathBuf::from(root),
            project_path: project_path.map(PathBuf::from),
            shared_worktree: false,
            authority_spec: Default::default(),
            plugin_state: HashMap::new(),
            last_focused_at: None,
            kept: Kept::default(),
        }
    }

    fn env_with(windows: Vec<PersistedWindow>) -> PersistedWindows {
        PersistedWindows { windows }
    }

    fn id(s: &str) -> fresh_core::WindowId {
        fresh_core::WindowId::from_string(s)
    }

    #[test]
    fn pick_active_never_crosses_projects() {
        // Regression for the orchestration bug: launching in /repoB
        // must never bring up a session rooted in /repoA, even when
        // /repoA holds newer sessions.
        let env = env_with(vec![
            make_window("ws-1", "/repoB", Some("/repoB")),
            make_window("ws-2", "/repoA", Some("/repoA")),
            make_window("ws-3", "/repoA", Some("/repoA")),
        ]);
        let picked =
            pick_active_window_for_cwd(Some(&env), Path::new("/repoB"), &Machine::ThisComputer)
                .expect("a /repoB session exists");
        assert_eq!(picked.id, id("ws-1"), "must pick the /repoB session");
    }

    #[test]
    fn pick_active_prefers_a_file_with_its_own_id() {
        // A legacy file the registry minted an id for as it read it is
        // newer by id than any, but a workspace that has its id wins.
        let mut legacy = make_window("ws-9", "/repoA", Some("/repoA"));
        legacy.durable = false;
        let env = env_with(vec![make_window("ws-2", "/repoA", Some("/repoA")), legacy]);
        let picked =
            pick_active_window_for_cwd(Some(&env), Path::new("/repoA"), &Machine::ThisComputer)
                .expect("matching window");
        assert_eq!(picked.id, id("ws-2"));
    }

    #[test]
    fn pick_active_here_skips_the_same_path_on_another_machine() {
        // #4090: `/home/me` over SSH is not this computer's `/home/me`.
        use crate::services::authority::{RemoteAgentSpec, RemoteTransportSpec};
        let mut remote = make_window("ws-9", "/home/me", None);
        remote.authority_spec =
            crate::services::authority::SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
                transport: RemoteTransportSpec::Ssh {
                    user: None,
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
            });
        let far = remote.authority_spec.host().machine();
        let mut other = remote.clone();
        if let crate::services::authority::SessionAuthoritySpec::RemoteAgent(agent) =
            &mut other.authority_spec
        {
            if let RemoteTransportSpec::Ssh { host, .. } = &mut agent.transport {
                *host = "elsewhere".into();
            }
        }
        let only_other = env_with(vec![other]);
        let cwd = Path::new("/home/me");
        assert!(
            pick_active_window_for_cwd(Some(&only_other), cwd, &far).is_none(),
            "two remote machines are not one"
        );
        let mut older_remote = remote.clone();
        older_remote.id = id("ws-1");
        let env = env_with(vec![make_window("ws-2", "/home/me", None), older_remote]);
        let there = pick_active_window_for_cwd(Some(&env), cwd, &far).expect("the remote one");
        assert_eq!(there.id, id("ws-1"), "though the local one is newer");
        let env = env_with(vec![make_window("ws-2", "/home/me", None), remote]);
        let here = pick_active_window_for_cwd(Some(&env), cwd, &Machine::ThisComputer)
            .expect("the local one");
        assert_eq!(here.id, id("ws-2"), "though the remote one is newer");
    }

    #[test]
    fn pick_active_falls_back_to_most_recent_session_for_cwd() {
        // The newest session is in another project, so for /repoA we pick
        // the most-recently-created /repoA session (greatest id), not the
        // first.
        let env = env_with(vec![
            make_window("ws-2", "/repoA", Some("/repoA")),
            make_window("ws-7", "/repoA", Some("/repoA")),
            make_window("ws-9", "/repoB", Some("/repoB")),
        ]);
        let picked =
            pick_active_window_for_cwd(Some(&env), Path::new("/repoA"), &Machine::ThisComputer)
                .expect("matching window");
        assert_eq!(
            picked.id,
            id("ws-7"),
            "fall back to the most recent /repoA session"
        );
    }

    #[test]
    fn pick_active_returns_none_when_no_window_matches_cwd() {
        // No session for this cwd → caller boots a clean base window.
        let env = env_with(vec![
            make_window("ws-1", "/repoA", Some("/repoA")),
            make_window("ws-2", "/repoB", Some("/repoB")),
        ]);
        assert!(pick_active_window_for_cwd(
            Some(&env),
            Path::new("/repoC"),
            &Machine::ThisComputer
        )
        .is_none());
    }

    #[test]
    fn pick_active_falls_back_to_root_when_project_path_missing() {
        // Legacy v1-migrated entries may lack project_path; match on root.
        let env = env_with(vec![
            make_window("ws-1", "/repoA", None),
            make_window("ws-2", "/repoB", None),
        ]);
        let picked =
            pick_active_window_for_cwd(Some(&env), Path::new("/repoA"), &Machine::ThisComputer)
                .expect("matching window");
        assert_eq!(picked.id, id("ws-1"));
    }

    #[test]
    fn global_paths_are_independent_of_working_dir() {
        // v2: persistence is global, not per-cwd. Two different
        // cwds resolve to the same file path so the user sees
        // their full session history regardless of where the
        // editor was launched from.
        let data_dir = Path::new("/tmp/fresh-data");
        let a = global_windows_path(data_dir);
        let b = global_windows_path(data_dir);
        assert_eq!(a, b);
        assert_eq!(a, data_dir.join("orchestrator").join("windows.json"));
    }

    #[test]
    fn discover_gcs_missing_dirs_and_yields_one_session_per_existing_dir() {
        use crate::model::filesystem::StdFileSystem;
        let data = tempfile::tempdir().unwrap();
        let data_dir = data.path();
        let ws_dir = workspaces_dir(data_dir);
        std::fs::create_dir_all(&ws_dir).unwrap();

        // A workspace file for an existing dir...
        let live = tempfile::tempdir().unwrap();
        let live_root = live.path().canonical().unwrap();
        let live_file = ws_dir.join("live.json");
        std::fs::write(
            &live_file,
            serde_json::to_vec(&serde_json::json!({
                "working_dir": live_root, "label": "live-session",
            }))
            .unwrap(),
        )
        .unwrap();

        // ...and one for a directory that does not exist.
        let dead_file = ws_dir.join("dead.json");
        std::fs::write(
            &dead_file,
            serde_json::to_vec(&serde_json::json!({
                "working_dir": "/no/such/dir/anywhere", "label": "dead",
            }))
            .unwrap(),
        )
        .unwrap();

        let fs = StdFileSystem;
        let sessions = discover_sessions(&fs, data_dir, None);

        assert_eq!(sessions.len(), 1, "only the existing dir yields a session");
        assert_eq!(sessions[0].root, live_root);
        assert_eq!(sessions[0].label, "live-session");
        assert!(!dead_file.exists(), "the dead dir's cache file was GC'd");
        assert!(live_file.exists(), "the live cache file is kept");
    }

    #[test]
    fn discover_reads_authority_spec_so_remote_sessions_arent_lost() {
        // A session that was running on a remote backend persists an
        // `authority_spec` in its workspace file; discovery must surface it
        // (so restore can reconnect rather than degrade to local). A file
        // without the field reads back as `Local` — back-compat for sessions
        // written before per-session backends existed.
        use crate::model::filesystem::StdFileSystem;
        use crate::services::authority::{
            AuthorityPayload, FilesystemSpec, SessionAuthoritySpec, SpawnerSpec,
            TerminalWrapperSpec,
        };
        let data = tempfile::tempdir().unwrap();
        let data_dir = data.path();
        let ws_dir = workspaces_dir(data_dir);
        std::fs::create_dir_all(&ws_dir).unwrap();

        let remote_root = tempfile::tempdir().unwrap();
        let remote_root = remote_root.path().canonical().unwrap();
        let spec = SessionAuthoritySpec::Plugin(AuthorityPayload {
            filesystem: FilesystemSpec::Local,
            spawner: SpawnerSpec::DockerExec {
                container_id: "abc123".into(),
                user: Some("vscode".into()),
                workspace: Some("/workspaces/proj".into()),
                env: Vec::new(),
            },
            terminal_wrapper: TerminalWrapperSpec::HostShell,
            display_label: "Container:abc123".into(),
            place_name: None,
            path_translation: None,
        });
        std::fs::write(
            ws_dir.join("remote.json"),
            serde_json::to_vec(&serde_json::json!({
                "working_dir": remote_root,
                "label": "remote-session",
                "authority_spec": spec,
            }))
            .unwrap(),
        )
        .unwrap();

        // A plain local session with no `authority_spec` field at all.
        let local_root = tempfile::tempdir().unwrap();
        let local_root = local_root.path().canonical().unwrap();
        std::fs::write(
            ws_dir.join("local.json"),
            serde_json::to_vec(&serde_json::json!({
                "working_dir": local_root, "label": "local-session",
            }))
            .unwrap(),
        )
        .unwrap();

        let fs = StdFileSystem;
        let sessions = discover_sessions(&fs, data_dir, None);

        let remote = sessions
            .iter()
            .find(|s| s.label == "remote-session")
            .expect("remote session discovered");
        assert_eq!(
            remote.authority_spec, spec,
            "the remote backend spec round-trips through discovery"
        );
        let local = sessions
            .iter()
            .find(|s| s.label == "local-session")
            .expect("local session discovered");
        assert_eq!(
            local.authority_spec,
            SessionAuthoritySpec::Local,
            "a session with no persisted spec reads back as Local"
        );
    }

    #[test]
    fn discover_keeps_remote_session_whose_root_is_absent_locally() {
        // Regression: a running SSH session persists a `working_dir` that is a
        // path on the *remote* host — it does not (and need not) exist on the
        // local filesystem. Discovery runs the GC check against the local
        // filesystem, so before the fix `is_dir` answered `Ok(false)` and the
        // remote session's workspace file was deleted on the next boot,
        // dropping it from the Orchestrator dock. A remote session must survive
        // discovery even though its root is absent locally.
        use crate::model::filesystem::StdFileSystem;
        use crate::services::authority::{
            RemoteAgentSpec, RemoteTransportSpec, SessionAuthoritySpec,
        };
        let data = tempfile::tempdir().unwrap();
        let data_dir = data.path();
        let ws_dir = workspaces_dir(data_dir);
        std::fs::create_dir_all(&ws_dir).unwrap();

        // A path that does not exist on the local filesystem — it lives on the
        // remote host the SSH session is rooted at.
        let remote_only_root = "/home/remote-user/project-on-remote-host";
        assert!(
            !Path::new(remote_only_root).exists(),
            "test precondition: the remote root must not exist locally"
        );
        let spec = SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
            transport: RemoteTransportSpec::Ssh {
                user: Some("remote-user".into()),
                host: "example.com".into(),
                port: None,
                identity_file: None,
                remote_path: Some(remote_only_root.into()),
                extra_args: Vec::new(),
            },
            base_env: Vec::new(),
            window: true,
            label: Some("ssh-session".into()),
            command: None,
            adopt_window: None,
        });
        std::fs::write(
            ws_dir.join("ssh.json"),
            serde_json::to_vec(&serde_json::json!({
                "working_dir": remote_only_root,
                "label": "ssh-session",
                "authority_spec": spec,
            }))
            .unwrap(),
        )
        .unwrap();

        let fs = StdFileSystem;
        let sessions = discover_sessions(&fs, data_dir, None);

        let ssh = sessions
            .iter()
            .find(|s| s.label == "ssh-session")
            .expect("the SSH session survives discovery despite a remote-only root");
        assert_eq!(ssh.authority_spec, spec);
        assert!(
            ws_dir.join("ssh.json").exists(),
            "the remote session's workspace file must not be GC'd"
        );
    }

    #[test]
    fn migrate_folds_windows_json_into_workspace_files_and_retires_it() {
        use crate::model::filesystem::StdFileSystem;
        let data = tempfile::tempdir().unwrap();
        let data_dir = data.path();
        let proj = tempfile::tempdir().unwrap();
        let proj_root = proj.path().canonical().unwrap();

        // An existing per-dir workspace file with no label yet.
        let ws_path = workspace_file_for(data_dir, &proj_root);
        std::fs::create_dir_all(ws_path.parent().unwrap()).unwrap();
        std::fs::write(
            &ws_path,
            serde_json::to_vec(&serde_json::json!({ "working_dir": proj_root })).unwrap(),
        )
        .unwrap();

        // A legacy windows.json naming that session with a label.
        let global_p = global_windows_path(data_dir);
        std::fs::create_dir_all(global_p.parent().unwrap()).unwrap();
        std::fs::write(
            &global_p,
            serde_json::to_vec(&serde_json::json!({
                "version": 2, "active": 1, "next_id": 2,
                "windows": [ { "id": 1, "label": "from-windows-json", "root": proj_root } ],
            }))
            .unwrap(),
        )
        .unwrap();

        let fs = StdFileSystem;
        migrate_windows_json_into_workspaces(&fs, data_dir);

        assert!(!global_p.exists(), "windows.json is retired");
        assert!(
            global_p.with_extension("json.retired.bak").exists(),
            "a .retired.bak is kept"
        );
        let val: serde_json::Value =
            serde_json::from_slice(&std::fs::read(&ws_path).unwrap()).unwrap();
        assert_eq!(
            val.get("label").and_then(|v| v.as_str()),
            Some("from-windows-json"),
            "the label was folded into the per-dir workspace file"
        );
    }

    #[test]
    fn plugin_state_is_kept_in_the_workspace_file_beside_the_rest() {
        let data = tempfile::tempdir().unwrap();
        let proj = tempfile::tempdir().unwrap();
        let ws = fresh_core::WindowId::from_string("ws-1");
        let registry = Registry::at(
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
            data.path().to_path_buf(),
        );
        let state = |k: &str| {
            registry
                .plugin_state(proj.path(), &ws)
                .unwrap()
                .get("p")
                .and_then(|m| m.get(k).cloned())
        };
        // Not kept yet: nothing to read, nowhere to write.
        assert!(registry.plugin_state(proj.path(), &ws).unwrap().is_empty());
        assert!(registry
            .set_plugin_state(
                proj.path(),
                &ws,
                "p".into(),
                "k".into(),
                Some(serde_json::json!(1))
            )
            .is_err());
        registry
            .write(&Record {
                stable_id: &ws,
                root: proj.path(),
                name: Some("mine"),
                host: &Default::default(),
                kept: &Kept::default(),
            })
            .unwrap();
        registry
            .set_plugin_state(
                proj.path(),
                &ws,
                "p".into(),
                "k".into(),
                Some(serde_json::json!([1, 2])),
            )
            .unwrap();
        assert_eq!(state("k"), Some(serde_json::json!([1, 2])));
        // The rest of the file is as it was.
        let file: serde_json::Value =
            serde_json::from_slice(&std::fs::read(registry.file(proj.path(), &ws)).unwrap())
                .unwrap();
        assert_eq!(file["label"], "mine");
        // Deleting the plugin's last key drops it, and the field with it.
        registry
            .set_plugin_state(proj.path(), &ws, "p".into(), "k".into(), None)
            .unwrap();
        assert_eq!(state("k"), None);
        let file: serde_json::Value =
            serde_json::from_slice(&std::fs::read(registry.file(proj.path(), &ws)).unwrap())
                .unwrap();
        assert!(file.get("session_plugin_state").is_none());
    }
}
