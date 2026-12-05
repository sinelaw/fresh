//! The orchestrator: one server, many workspaces.
//!
//! The server holds a registry of open workspaces ([`Workspace`]s), each a root
//! on a host with its own authority, trust, documents, terminals, processes,
//! watches and language servers. The command line's folder is the first;
//! clients open more (`workspace.open`) and close them (`workspace.close`).
//!
//! A client views one workspace: it names it in `hello` (or gets the first
//! open one), and every operation it sends after that is the workspace's.
//! Viewing another one is a new client (the web client reloads on
//! `?ws=<id>`), so a client never mixes two workspaces' documents. Every
//! client hears about every workspace — `workspace.added`,
//! `workspace.removed`, `workspace.changed`, `workspace.status`,
//! `orchestrator.folders` — for the dock.
//!
//! Each workspace also has what the user gave it: a name, a folder in the
//! dock (folders nest, `A/B`), a pin, when it was created and last worked
//! in (typed into one of its files or terminals), and, for a workspace made
//! on a new git worktree, that worktree. The workspaces are kept in the
//! user's registry on this machine ([`Registry`]: one file per workspace,
//! the editor's windows' among them), the dock's folders and machines
//! beside it. When the server starts, every workspace kept is listed
//! asleep: nothing runs for it, and its host is not reached, until a client
//! views it, a window takes it up, or it is opened again; one whose agents
//! were running starts at once, to take them up. A workspace that cannot
//! be started (its host unreachable, its folder gone) stays listed with
//! why, to retry or dismiss.

use crate::config::Config;
use crate::services::authority::SessionAuthoritySpec;
use crate::workspace_server::host::authority::{self, Authority, HostSpec};
use crate::workspace_server::host::detection::Detection;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::hub::Hub;
use crate::workspace_server::host::registry::{self, PersistedWindow, Registry};
pub use crate::workspace_server::host::registry::{Kept, Worktree};
use crate::workspace_server::host::root::{self, Fs, Root};
use crate::workspace_server::host::workspace::{args, Workspace};
use crate::workspace_server::protocol::msg;
use anyhow::{anyhow, Result};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

/// Milliseconds since the epoch.
pub fn now_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

/// What the user gave a workspace, and when it was made and last worked in.
#[derive(Clone, Debug)]
pub struct Meta {
    /// Its identity in the registry, which outlives this server's ids.
    pub stable_id: String,
    /// Its host, as the registry keeps it.
    pub host: SessionAuthoritySpec,
    /// The user's name for it; without one, it is named after its agent's
    /// terminal title, or its folder.
    pub name: Option<String>,
    /// Its folder in the dock, `""` for the top level.
    pub folder: String,
    pub pinned: bool,
    pub created: u64,
    pub worked: u64,
    pub worktree: Option<Worktree>,
    /// The agents running in it when the registry was last written, as the
    /// commands that take each up again (`claude --continue`, …): started
    /// again when the workspace is.
    pub resume: Vec<String>,
}

impl Meta {
    /// A workspace made now on `host`, new to the registry.
    pub fn new(host: SessionAuthoritySpec) -> Self {
        let now = now_ms();
        Meta {
            stable_id: crate::workspace::generate_stable_id(),
            host,
            name: None,
            folder: String::new(),
            pinned: false,
            created: now,
            worked: now,
            worktree: None,
            resume: Vec::new(),
        }
    }
}

/// A workspace as the registry keeps it.
#[derive(Clone, Debug)]
pub struct Record {
    pub id: u64,
    pub root: String,
    pub trusted: bool,
    pub meta: Meta,
}

impl Record {
    /// The workspace the registry found as `e`, under this server's `id`;
    /// none for a file that predates durable ids (its window gives it one
    /// when it next saves it).
    fn found(id: u64, e: PersistedWindow) -> Option<Record> {
        let k = e.kept;
        Some(Record {
            id,
            root: e.root.to_string_lossy().into_owned(),
            trusted: k.trusted,
            meta: Meta {
                stable_id: e.stable_id?,
                host: e.authority_spec,
                name: Some(e.label).filter(|l| !l.trim().is_empty()),
                folder: k.folder,
                pinned: k.pinned,
                created: k.created,
                worked: k.worked,
                worktree: k.worktree,
                resume: k.resume,
            },
        })
    }

    /// What the registry keeps of it beyond its folder, name and host.
    fn kept(&self) -> Kept {
        let m = &self.meta;
        Kept {
            trusted: self.trusted,
            folder: m.folder.clone(),
            pinned: m.pinned,
            created: m.created,
            worked: m.worked,
            worktree: m.worktree.clone(),
            resume: m.resume.clone(),
        }
    }

    /// Write it into its file in `registry`.
    fn keep(&self, registry: &Registry) {
        let m = &self.meta;
        let written = registry.write(&crate::workspace_server::host::registry::Record {
            stable_id: &m.stable_id,
            root: Path::new(&self.root),
            name: m.name.as_deref(),
            host: &m.host,
            kept: &self.kept(),
        });
        if let Err(e) = written {
            tracing::warn!("workspace {}: {e:#}", self.id);
        }
    }

    /// Write its state (agents running, when worked in) into its file in
    /// `registry`; its folder, name and host are written when they change.
    fn keep_state(&self, registry: &Registry) {
        let written =
            registry.write_kept(Path::new(&self.root), &self.meta.stable_id, &self.kept());
        if let Err(e) = written {
            tracing::warn!("workspace {}: {e:#}", self.id);
        }
    }
}

/// A machine the user declared: a name and how to reach it. This machine
/// is always there, undeclared; the hosts in the user's `~/.ssh/config`
/// are there too (`ssh_config`), without being declared.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Machine {
    #[serde(default)]
    pub name: String,
    pub host: HostSpec,
    /// Found in `~/.ssh/config` (not kept in the registry).
    #[serde(default)]
    pub ssh_config: bool,
}

/// The hosts `~/.ssh/config` (on this machine, whose `ssh` reaches them)
/// names: each `Host` alias that is not a pattern, in order, following
/// `Include` lines (relative to `~/.ssh`, without wildcards). Each is
/// reached by its alias, so `ssh` applies what the config says of it.
pub fn ssh_config_hosts(fs: &Fs, home: &Path) -> Vec<Machine> {
    fn read(fs: &Fs, path: &Path, home: &Path, depth: usize, out: &mut Vec<String>) {
        let Ok(bytes) = fs.read_file(root::host(path).as_host_path()) else {
            return;
        };
        for line in String::from_utf8_lossy(&bytes).lines() {
            let line = line.trim();
            let (key, rest) = line
                .split_once(|c: char| c.is_whitespace() || c == '=')
                .unwrap_or((line, ""));
            let words = rest
                .trim_start_matches(|c: char| c.is_whitespace() || c == '=')
                .split_whitespace();
            match key.to_ascii_lowercase().as_str() {
                "host" => out.extend(
                    words
                        .filter(|w| !w.contains(['*', '?', '!']))
                        .map(str::to_string),
                ),
                "include" if depth < 4 => {
                    for w in words.filter(|w| !w.contains(['*', '?'])) {
                        let p = match w.strip_prefix("~/") {
                            Some(r) => home.join(r),
                            None if w.starts_with('/') => PathBuf::from(w),
                            None => home.join(".ssh").join(w),
                        };
                        read(fs, &p, home, depth + 1, out);
                    }
                }
                _ => {}
            }
        }
    }
    let mut aliases = Vec::new();
    read(fs, &home.join(".ssh/config"), home, 0, &mut aliases);
    let mut seen = std::collections::BTreeSet::new();
    aliases
        .into_iter()
        .filter(|a| seen.insert(a.clone()))
        .map(|alias| Machine {
            name: alias.clone(),
            host: HostSpec::Ssh {
                target: alias,
                identity: None,
                options: Vec::new(),
            },
            ssh_config: true,
        })
        .collect()
}

/// The dock's own file beside the registry: its folders, and the
/// machines the user declared.
#[derive(Default, Serialize, Deserialize)]
struct Dock {
    #[serde(default)]
    folders: Vec<String>,
    #[serde(default)]
    machines: Vec<Machine>,
}

/// A change to the dock's folders.
enum Folder {
    /// A folder at this path (its parents too).
    Create(String),
    /// A folder renamed or moved: from, to.
    Rename(String, String),
    /// A folder gone; its workspaces move to its parent.
    Delete(String),
}

/// A server's own registry file, as servers kept one before the user's
/// registry was theirs too (`<data_dir>/workspace-server/orchestrator-
/// <port or session>.json`): folded into the user's registry once.
#[derive(Default, Deserialize)]
struct ServerFile {
    #[serde(default)]
    folders: Vec<String>,
    #[serde(default)]
    machines: Vec<Machine>,
    #[serde(default)]
    workspaces: Vec<ServerRecord>,
}

#[derive(Deserialize)]
struct ServerRecord {
    root: String,
    #[serde(default)]
    trusted: bool,
    host: HostSpec,
    #[serde(default)]
    name: Option<String>,
    #[serde(default)]
    folder: String,
    #[serde(default)]
    pinned: bool,
    #[serde(default)]
    created: u64,
    #[serde(default)]
    worked: u64,
    #[serde(default)]
    worktree: Option<Worktree>,
    #[serde(default)]
    resume: Vec<String>,
}

/// Fold the servers' own registry files under `registry` into it: each
/// workspace one of them kept that the registry does not have (the same
/// folder on the same host) becomes one of the registry's, their folders
/// and machines the dock's. Each file is set aside once folded
/// (`.migrated.bak`); one that can't be read is left for the next start.
fn fold_server_files(registry: &Registry) -> Result<()> {
    let dir = registry.data_dir.join("workspace-server");
    let Ok(entries) = registry.fs.read_dir(root::host(&dir).as_host_path()) else {
        return Ok(());
    };
    let files: Vec<PathBuf> = entries
        .into_iter()
        .filter(|e| e.name.starts_with("orchestrator-") && e.name.ends_with(".json"))
        .map(|e| dir.join(&e.name))
        .collect();
    if files.is_empty() {
        return Ok(());
    }
    let mut dock: Dock = registry.dock()?;
    let mut have: Vec<(PathBuf, SessionAuthoritySpec)> = registry
        .read(None)
        .into_iter()
        .map(|e| (registry::canonical_key(&e.root), e.authority_spec))
        .collect();
    for path in files {
        let Ok(bytes) = registry.fs.read_file(root::host(&path).as_host_path()) else {
            continue;
        };
        let Ok(file) = serde_json::from_slice::<ServerFile>(&bytes) else {
            continue;
        };
        for f in file.folders {
            if !dock.folders.contains(&f) {
                dock.folders.push(f);
            }
        }
        for m in file.machines {
            if !dock.machines.iter().any(|d| d.name == m.name) {
                dock.machines.push(m);
            }
        }
        for w in file.workspaces {
            let root = PathBuf::from(&w.root);
            let Ok(Some(host)) = w.host.spec(Some(&root)) else {
                continue;
            };
            let key = registry::canonical_key(&root);
            if have.iter().any(|(r, h)| *r == key && *h == host) {
                continue;
            }
            let mut meta = Meta::new(host.clone());
            meta.name = w.name;
            meta.folder = w.folder;
            meta.pinned = w.pinned;
            meta.created = w.created;
            meta.worked = w.worked;
            meta.worktree = w.worktree;
            meta.resume = w.resume;
            Record {
                id: 0,
                root: w.root,
                trusted: w.trusted,
                meta,
            }
            .keep(registry);
            have.push((key, host));
        }
        let aside = path.with_extension("json.migrated.bak");
        let _ = registry.fs.rename(
            root::host(&path).as_host_path(),
            root::host(&aside).as_host_path(),
        );
    }
    registry.write_dock(&dock);
    Ok(())
}

pub struct Orchestrator {
    pub hub: Arc<Hub>,
    workspaces: Mutex<BTreeMap<u64, Arc<Workspace>>>,
    /// Workspaces kept that are not started: asleep, or, with why, ones
    /// that could not be started.
    asleep: Mutex<BTreeMap<u64, (Record, Option<String>)>>,
    /// The dock's folders, in order.
    folders: Mutex<Vec<String>>,
    /// The machines the user declared, in order.
    machines: Mutex<Vec<Machine>>,
    /// Hosts reached to browse their folders, by label: a connection is
    /// made once and kept.
    reached: Mutex<BTreeMap<String, Arc<Authority>>>,
    next: AtomicU64,
    /// Network-like delays on every workspace's filesystem.
    slow: bool,
    /// Where its workspaces are kept; none: nothing is kept.
    store: Option<Registry>,
    /// The editor's configuration its workspaces' language servers are
    /// configured from; when none is given, each workspace's is loaded as
    /// the editor loads it for that folder.
    config: Option<Arc<Config>>,
    /// Where the editor keeps its configuration (the user's config file
    /// among it); the system's when none is given.
    dirs: Option<crate::config_io::DirectoryContext>,
    /// The trust and environment the hosts' programs run with.
    host_env: authority::HostEnv,
    /// What tells a terminal waits on the user ([`Self::detection`]).
    detection: Arc<Detection>,
    /// The workspaces the registry does not keep: ones an editor's windows
    /// brought, each on the window's own backend ([`Self::adopt`]), that no
    /// client has opened since (the windows keep them), and ones on the
    /// agent here, which go with this server.
    adopted: Mutex<std::collections::HashSet<u64>>,
    /// How many editor windows are clients of each workspace
    /// ([`Self::adopt`]); a workspace they hold is not closed under them.
    windows: Mutex<BTreeMap<u64, usize>>,
    /// Held while a workspace is found or made for a folder, so two asking
    /// for one folder at once get one workspace.
    joining: Mutex<()>,
    /// The whole registry has been read ([`Self::load`]): until something
    /// lists every workspace, only the folders asked for are read.
    loaded: std::sync::atomic::AtomicBool,
    /// The workspaces a client of the server asked for (opened from the
    /// dock, viewed, started again, taken up with their agents): they stay
    /// started when the last editor window on them goes. Others a window
    /// started go back to sleep with it.
    held: Mutex<std::collections::HashSet<u64>>,
    /// The composite buffers laid out for clients that run the editor's
    /// plugins (`composite.*`).
    composites: crate::workspace_server::host::composites::Composites,
    /// The plugins' staging directories (`scratch.*`).
    scratch: crate::workspace_server::host::scratch::Scratch,
    /// Each client's file-explorer decorations and slot overrides.
    explorers: crate::workspace_server::host::explorer::Explorers,
    /// Each client's session layers over the configuration (`config.set`,
    /// `config.declare`).
    session_config: crate::workspace_server::host::session_config::SessionConfigs,
}

/// How a new workspace's folder is made: a new git worktree, on a new
/// branch cut from `base` (default: the repository's default branch).
pub struct WorktreePlan<'a> {
    /// The worktree's name, and its branch's (default: `<repo>-N`).
    pub branch: Option<&'a str>,
    pub base: Option<&'a str>,
}

/// What `workspace.open` asks for.
pub struct Open<'a> {
    pub host: HostSpec,
    pub root: &'a str,
    pub trusted: bool,
    /// A command to run in a terminal once it is open: an agent session.
    pub agent: Option<&'a str>,
    /// The command that takes that agent up again after a restart.
    pub agent_resume: Option<&'a str>,
    /// A new git worktree of the repository `root` is in, instead of
    /// `root` itself.
    pub worktree: Option<WorktreePlan<'a>>,
    pub name: Option<&'a str>,
    pub folder: &'a str,
}

impl<'a> Open<'a> {
    /// The folder `root` on `host` as it is: no agent, no worktree, no
    /// name, at the dock's top level.
    pub fn new(host: HostSpec, root: &'a str, trusted: bool) -> Self {
        Open {
            host,
            root,
            trusted,
            agent: None,
            agent_resume: None,
            worktree: None,
            name: None,
            folder: "",
        }
    }
}

/// `path` as the user wrote it: `""` and `~` are the home folder, `~/…`
/// is under it.
fn under_home(home: &Path, path: &str) -> PathBuf {
    match path.trim() {
        "" | "~" => home.to_path_buf(),
        p => match p.strip_prefix("~/") {
            Some(rest) => home.join(rest),
            None => PathBuf::from(p),
        },
    }
}

/// Run `git` with `args` in `cwd` on the host; its output, or its last
/// line of complaint.
fn git(authority: &Authority, args: &[&str], cwd: &Path) -> Result<String> {
    let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
    let out = authority
        .run("git", &args, cwd)
        .map_err(|e| err(Code::Failed, format!("cannot run git: {e}")))?;
    if out.exit_code != 0 {
        let line = out
            .stderr
            .lines()
            .rfind(|l| !l.trim().is_empty())
            .unwrap_or("git failed");
        let code = if line.contains("already exists") {
            Code::Exists
        } else {
            Code::Failed
        };
        return Err(err(code, line.trim().to_string()));
    }
    Ok(out.stdout.trim().to_string())
}

impl Orchestrator {
    pub fn new(slow: bool, store: Option<Registry>) -> Self {
        Orchestrator {
            hub: Arc::default(),
            workspaces: Mutex::default(),
            asleep: Mutex::default(),
            folders: Mutex::default(),
            machines: Mutex::default(),
            reached: Mutex::default(),
            next: AtomicU64::new(0),
            slow,
            store,
            config: None,
            dirs: None,
            detection: Arc::default(),
            host_env: authority::HostEnv::default(),
            adopted: Mutex::default(),
            windows: Mutex::default(),
            joining: Mutex::default(),
            loaded: std::sync::atomic::AtomicBool::new(false),
            held: Mutex::default(),
            composites: Default::default(),
            scratch: Default::default(),
            explorers: Default::default(),
            session_config: Default::default(),
        }
    }

    /// Workspaces configure their language servers from `config` (an
    /// editor hosting the server in its process gives its own).
    pub fn with_config(mut self, config: Arc<Config>) -> Self {
        crate::workspace_server::host::languages::configure(&config);
        self.config = Some(config);
        self
    }

    /// The editor's configuration is kept in `dirs` (not the system's
    /// directories): for tests.
    pub fn with_directories(mut self, dirs: crate::config_io::DirectoryContext) -> Self {
        self.dirs = Some(dirs);
        self
    }

    /// The rules terminals are read by, from the data folder's rules file
    /// (the registry's data folder: the editor's) once one can be told.
    fn detection(&self) -> Arc<Detection> {
        self.detection.init(|| {
            let data = match &self.store {
                Some(r) => Some(r.data_dir.clone()),
                None => self.directories().map(|d| d.data_dir),
            };
            data.map(|d| crate::workspace_server::host::detection::folder(&d))
        });
        self.detection.clone()
    }

    /// Where the editor keeps its configuration, when that can be told.
    fn directories(&self) -> Option<crate::config_io::DirectoryContext> {
        self.dirs
            .clone()
            .or_else(|| crate::config_io::DirectoryContext::from_system().ok())
    }

    /// The configuration of a workspace at `root`: the one given, else the
    /// editor's layers (system, user, the project's) as the editor loads
    /// them for that folder, else the defaults.
    fn config_for(&self, root: &Path) -> Arc<Config> {
        self.config.clone().unwrap_or_else(|| {
            Arc::new(
                self.directories()
                    .map(|dirs| Config::load_with_layers(&dirs, root))
                    .unwrap_or_default(),
            )
        })
    }

    /// The folder whose configuration client `client` follows: its
    /// workspace's root, or the server's own folder when it views none.
    fn config_root(&self, client: u64) -> PathBuf {
        match self.viewed(client) {
            Ok(s) => s.ws.root.clone(),
            Err(_) => std::env::current_dir().unwrap_or_default(),
        }
    }

    /// The configuration client `client` reads: the editor's for its
    /// workspace's folder `root`, with the client's session over it
    /// ([`crate::workspace_server::host::session_config`]).
    fn client_config(&self, client: u64, root: &Path) -> Config {
        self.session_config.resolve(client, &self.config_for(root))
    }

    /// `keymap.get`, `settings.get` and `settings.set` (see
    /// [`crate::workspace_server::host::settings`]): the editor's keymap and
    /// settings as its configuration for the client's workspace has them;
    /// `config.*`, that configuration.
    fn editor_settings(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        use crate::workspace_server::host::settings;
        let root = self.config_root(client);
        let resolved = |config: Config| -> Result<Value> {
            Ok(serde_json::to_value(msg::ResolvedConfig {
                config: serde_json::to_value(&config)?,
            })?)
        };
        Ok(match op {
            "keymap.get" => {
                let _: msg::KeymapGet = args(op, m)?;
                serde_json::to_value(settings::keymap(&self.client_config(client, &root)))?
            }
            "settings.get" => {
                let _: msg::SettingsGet = args(op, m)?;
                serde_json::to_value(settings::settings(&self.client_config(client, &root))?)?
            }
            "config.get" => {
                let _: msg::ConfigGet = args(op, m)?;
                resolved(self.client_config(client, &root))?
            }
            // A plugin's `setSetting`, for the client's session, as the
            // editor's `handle_set_setting` checks and keeps it.
            "config.set" => {
                let r: msg::ConfigSet = args(op, m)?;
                let now = self.client_config(client, &root);
                self.session_config.set(client, &now, &r.path, r.value)?;
                resolved(self.client_config(client, &root))?
            }
            // A plugin's settings field declared (`defineConfigX`): its
            // default, for the client's session, as the editor's
            // `handle_add_plugin_config_field` lays it.
            "config.declare" => {
                let r: msg::ConfigDeclare = args(op, m)?;
                self.session_config
                    .declare(client, r.plugin, &r.method, &r.field, &r.options, &r.order)?;
                resolved(self.client_config(client, &root))?
            }
            "status.register" => {
                let r: msg::StatusRegister = args(op, m)?;
                self.session_config
                    .register_token(client, &r.plugin, &r.token, &r.title)?;
                serde_json::to_value(msg::Empty {})?
            }
            "config.indentation" => {
                let r: msg::ConfigIndentation = args(op, m)?;
                // The editor's own resolution for a buffer it opens: a
                // file's `.editorconfig` (read through the workspace's
                // filesystem), then the language's and global settings.
                let mut buffer = crate::state::BufferSettings::default();
                if let (Some(path), Ok(s)) = (&r.path, self.viewed(client)) {
                    buffer.editorconfig = crate::services::editorconfig::resolve_for_file(
                        &*s.ws.fs(),
                        Path::new(path),
                    );
                }
                buffer.apply_config(&crate::config::BufferConfig::resolve(
                    &self.client_config(client, &root),
                    r.language.as_deref(),
                ));
                serde_json::to_value(msg::Indentation {
                    tab_size: buffer.tab_size,
                    use_tabs: buffer.use_tabs,
                })?
            }
            // As the editor's `handle_save_setting` checks the path and
            // writes it (`persist_config_pointer`).
            "settings.pages" | "settings.entry" | "settings.entry_save" | "settings.save" => {
                use crate::workspace_server::host::settings_ui;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                let config = self.client_config(client, &root);
                let plugins = self.session_config.schemas(client);
                let tokens = self.session_config.tokens(client);
                let w = settings_ui::Workspace {
                    dirs: &dirs,
                    root: &root,
                    config: &config,
                    plugins: &plugins,
                    tokens: &tokens,
                };
                match op {
                    "settings.pages" => serde_json::to_value(settings_ui::get(&w, args(op, m)?)?)?,
                    "settings.entry" => {
                        serde_json::to_value(settings_ui::entry(&w, args(op, m)?)?)?
                    }
                    "settings.entry_save" => {
                        serde_json::to_value(settings_ui::entry_save(&w, args(op, m)?)?)?
                    }
                    _ => {
                        let r: msg::SettingsSave = args(op, m)?;
                        let layer = r.layer.clone();
                        let written = settings_ui::save(&w, r)?;
                        // The files hold them now: a session's value there
                        // is superseded, as the editor's is.
                        for pointer in &written {
                            self.session_config.saved(pointer);
                        }
                        if !written.is_empty() {
                            self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                        }
                        let now = self.client_config(client, &root);
                        let after = settings_ui::Workspace { config: &now, ..w };
                        serde_json::to_value(settings_ui::after_save(&after, &layer)?)?
                    }
                }
            }
            "config.save" => {
                let r: msg::ConfigSave = args(op, m)?;
                let pointer = crate::app::json_pointer_for_dot_path(&r.path);
                if !crate::app::pointer_is_a_real_setting(&r.path, &pointer, &r.value) {
                    fail!(BadRequest, "saveSetting({}): not a config setting", r.path);
                }
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                crate::app::persist_config_pointer_in(dirs, &root, &pointer, r.value)
                    .map_err(|e| err(Code::Failed, format!("saveSetting({}): {e}", r.path)))?;
                // The file holds it now: a session's value there is
                // superseded, as the editor's is.
                self.session_config.saved(&pointer);
                self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                json!({})
            }
            _ => {
                let r: msg::SettingsSet = args(op, m)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                settings::set(dirs, &root, &self.config_for(&root), &r.name, r.value)?;
                if let Some((_, pointer)) = settings::SETTINGS.iter().find(|(n, _)| *n == r.name) {
                    self.session_config.saved(pointer);
                }
                self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                serde_json::to_value(settings::settings(&self.client_config(client, &root))?)?
            }
        })
    }

    /// Hosts run their programs with `host_env`'s trust and environment:
    /// an editor hosting the server in its process gives its own.
    pub fn with_host_env(mut self, host_env: authority::HostEnv) -> Self {
        self.host_env = host_env;
        self
    }

    /// The workspace kept for `root` that an editor launched there reopens
    /// ([`registry::pick_active_window_for_cwd`]), by its stable id.
    pub fn reopened_at(&self, root: &Path) -> Option<String> {
        let found = self.registered(root, registry::WorkspaceScope::LaunchDir)?;
        registry::pick_active_window_for_cwd(Some(&found), root)?
            .stable_id
            .clone()
    }

    /// The workspaces the registry keeps in `scope` of `at` (an editor's
    /// windows are built from these), each listed by the server from now
    /// on, asleep until something asks for it. None without a registry.
    pub(crate) fn registered(
        &self,
        at: &Path,
        scope: registry::WorkspaceScope,
    ) -> Option<registry::PersistedWindows> {
        let store = self.store.as_ref()?;
        if scope == registry::WorkspaceScope::All {
            self.loaded.store(true, Ordering::SeqCst);
        }
        let found =
            registry::read_persisted_windows(store.fs.as_ref(), &store.data_dir, at, scope)?;
        self.found(&found.windows);
        Some(found)
    }

    /// The folder of the local workspace focused last, of all the registry
    /// keeps ([`registry::last_used_workspace_root`]).
    pub fn last_used_root(&self) -> Option<PathBuf> {
        let all = self.store.as_ref()?.data_dir.clone();
        registry::last_used_workspace_root(self.registered(&all, registry::WorkspaceScope::All)?)
    }

    /// List the workspaces in `found` the server does not know yet, asleep.
    fn found(&self, found: &[PersistedWindow]) {
        let mut known: std::collections::HashSet<String> = self
            .workspaces
            .lock()
            .unwrap()
            .values()
            .map(|s| s.meta().stable_id)
            .collect();
        let mut asleep = self.asleep.lock().unwrap();
        known.extend(asleep.values().map(|(r, _)| r.meta.stable_id.clone()));
        for e in found {
            if e.stable_id.as_ref().is_none_or(|sid| known.contains(sid)) {
                continue;
            }
            let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
            if let Some(r) = Record::found(id, e.clone()) {
                known.insert(r.meta.stable_id.clone());
                asleep.insert(id, (r, None));
            }
        }
    }

    /// Read the registry's workspaces at `root`, or, with none, all of
    /// them (once).
    fn load(&self, root: Option<&Path>) {
        let Some(store) = &self.store else {
            return;
        };
        match root {
            Some(root) => {
                self.registered(root, registry::WorkspaceScope::LaunchDir);
            }
            None => {
                if !self.loaded.load(Ordering::SeqCst) {
                    let all = store.data_dir.clone();
                    self.registered(&all, registry::WorkspaceScope::All);
                }
            }
        }
    }

    pub fn workspace(&self, id: u64) -> Option<Arc<Workspace>> {
        self.workspaces.lock().unwrap().get(&id).cloned()
    }

    /// Every workspace, in the order opened: the started ones, and the ones
    /// asleep (no `status`; `error` when one could not be started).
    pub fn list(&self) -> Vec<Value> {
        self.load(None);
        let sessions: Vec<Arc<Workspace>> =
            self.workspaces.lock().unwrap().values().cloned().collect();
        let mut out: Vec<(u64, Value)> = sessions.iter().map(|s| (s.id, s.entry())).collect();
        for (id, (r, why)) in self.asleep.lock().unwrap().iter() {
            out.push((*id, asleep_entry(r, why.as_deref())));
        }
        out.sort_by_key(|(id, _)| *id);
        out.into_iter().map(|(_, e)| e).collect()
    }

    pub fn folders(&self) -> Vec<String> {
        self.folders.lock().unwrap().clone()
    }

    /// The machines the user declared, as kept.
    pub fn machines(&self) -> Vec<Machine> {
        self.machines.lock().unwrap().clone()
    }

    /// Every machine to choose from: the declared ones, then the hosts in
    /// `~/.ssh/config` not declared under the same name.
    pub fn all_machines(&self) -> Vec<Machine> {
        let mut out = self.machines();
        let fs = authority::Authority::local().fs();
        if let Ok(home) = fs.home_dir() {
            for m in ssh_config_hosts(&fs, &PathBuf::from(home)) {
                if !out.iter().any(|d| d.name == m.name) {
                    out.push(m);
                }
            }
        }
        out
    }

    /// `host`'s authority: this machine's, or a connection made once and
    /// kept.
    fn reach(&self, host: &HostSpec) -> Result<Arc<Authority>> {
        if *host == HostSpec::Local {
            return Ok(Arc::new(authority::Authority::local_with(&self.host_env)));
        }
        let key = host.label();
        if let Some(a) = self.reached.lock().unwrap().get(&key) {
            return Ok(a.clone());
        }
        let a = authority::connect(host, None, self.slow, &self.host_env)
            .map_err(|e| err(Code::Failed, format!("cannot reach {key}: {e}")))?;
        self.reached.lock().unwrap().insert(key, a.clone());
        Ok(a)
    }

    /// Whether `path` on `host` is in a git work tree, as git says (a
    /// repository's folder, a worktree's, or a folder inside one), and its
    /// top folder when it is.
    fn git_of(&self, host: &HostSpec, path: &str) -> Result<Value> {
        let authority = self.reach(host)?;
        let home = PathBuf::from(authority.fs().home_dir()?);
        let dir = under_home(&home, path);
        if !authority
            .fs()
            .is_dir(root::host(&dir).as_host_path())
            .unwrap_or(false)
        {
            return Ok(json!({ "repo": false, "folder": false }));
        }
        Ok(
            match git(&authority, &["rev-parse", "--show-toplevel"], &dir) {
                Ok(top) => json!({ "repo": true, "folder": true, "toplevel": top }),
                Err(_) => json!({ "repo": false, "folder": true }),
            },
        )
    }

    /// Declare a machine (it is reached first, so one that cannot be is
    /// refused), or redeclare one of the same name.
    fn add_machine(&self, mut machine: Machine) -> Result<Vec<Machine>> {
        // Unnamed, a machine is called by its host.
        if machine.name.trim().is_empty() {
            machine.name = match &machine.host {
                HostSpec::Ssh { target, .. } => target.clone(),
                h => h.label(),
            };
        }
        machine.ssh_config = false;
        if machine.host == HostSpec::Local {
            fail!(BadRequest, "this machine is always there");
        }
        self.reached.lock().unwrap().remove(&machine.host.label());
        self.reach(&machine.host)?;
        {
            let mut ms = self.machines.lock().unwrap();
            ms.retain(|m| m.name != machine.name);
            ms.push(machine);
        }
        self.keep_dock();
        Ok(self.all_machines())
    }

    /// Forget declared machine `name` (a host of `~/.ssh/config` stays,
    /// undeclared); every machine to choose from after.
    fn remove_machine(&self, name: &str) -> Vec<Machine> {
        self.machines.lock().unwrap().retain(|m| m.name != name);
        self.keep_dock();
        self.all_machines()
    }

    /// The folders in `path` on `host` (`~` and a path under it start at
    /// the home folder there), for choosing a workspace's root.
    fn browse(&self, host: &HostSpec, path: &str) -> Result<Value> {
        let fs = self.reach(host)?.fs();
        let home = PathBuf::from(fs.home_dir()?);
        let dir = under_home(&home, path);
        let mut dirs: Vec<Value> = fs
            .read_dir(root::host(&dir).as_host_path())
            .map_err(|e| anyhow::Error::new(e).context(dir.display().to_string()))?
            .into_iter()
            .filter(|e| {
                matches!(
                    e.entry_type,
                    fresh_editor_core::model::filesystem::EntryType::Directory
                ) || e.symlink_target_is_dir
            })
            .map(|e| json!({ "name": e.name, "path": dir.join(&e.name).to_string_lossy() }))
            .collect();
        dirs.sort_by(|a, b| {
            let key = |v: &Value| v["name"].as_str().unwrap_or("").to_lowercase();
            key(a).cmp(&key(b))
        });
        Ok(json!({
            "path": dir.to_string_lossy(),
            "parent": dir.parent().map(|p| p.to_string_lossy().into_owned()),
            "home": home.to_string_lossy(),
            "dirs": dirs,
        }))
    }

    /// Write the dock down (when there is a registry).
    fn keep_dock(&self) {
        if let Some(registry) = &self.store {
            registry.write_dock(&Dock {
                folders: self.folders(),
                machines: self.machines(),
            });
        }
    }

    /// Write what the registry keeps of `record` (when there is one).
    fn keep(&self, record: &Record) {
        if let Some(registry) = &self.store {
            record.keep(registry);
        }
    }

    /// Write session `s` down, when the registry keeps it.
    fn keep_workspace(&self, s: &Workspace) {
        if !self.adopted.lock().unwrap().contains(&s.id) {
            self.keep(&s.record());
        }
    }

    /// Write the state of session `s` down (not its name: a client may
    /// have renamed it since), when the registry keeps it.
    fn keep_workspace_state(&self, s: &Workspace) {
        if let (false, Some(registry)) = (self.adopted.lock().unwrap().contains(&s.id), &self.store)
        {
            s.record().keep_state(registry);
        }
    }

    /// Write the state of every started workspace the registry keeps
    /// down, with the agents running in each now, and the dock.
    fn save(&self) {
        self.keep_dock();
        let sessions: Vec<Arc<Workspace>> =
            self.workspaces.lock().unwrap().values().cloned().collect();
        for s in sessions {
            self.keep_workspace_state(&s);
        }
    }

    /// List the workspaces the registry keeps, asleep, with the dock's
    /// folders and machines; one whose agents were running starts, to take
    /// them up. A registry that can't be read is an error: nothing is
    /// listed, so nothing is written over it.
    pub fn restore(&self) -> Result<()> {
        self.open_registry()?;
        self.load(None);
        let agents: Vec<u64> = self
            .asleep
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, (r, _))| r.trusted && !r.meta.resume.is_empty())
            .map(|(id, _)| *id)
            .collect();
        for id in agents {
            match self.wake(id, None) {
                Ok(_) => {
                    self.held.lock().unwrap().insert(id);
                }
                Err(e) => tracing::warn!("workspace {id}: its agents were not taken up: {e:#}"),
            }
        }
        Ok(())
    }

    /// The dock's folders and machines from the registry, with the files a
    /// server kept before it was the registry's folded in. The workspaces
    /// are read as they are asked for ([`Self::load`]). An editor's server
    /// does this much; [`Self::restore`] the rest.
    pub fn open_registry(&self) -> Result<()> {
        let Some(registry) = &self.store else {
            return Ok(());
        };
        fold_server_files(registry)?;
        let dock: Dock = registry.dock()?;
        *self.folders.lock().unwrap() = dock.folders;
        *self.machines.lock().unwrap() = dock.machines;
        Ok(())
    }

    /// Start asleep workspace `id`: on `host` when a window brings it,
    /// else reached the way the registry keeps it. One that can't be stays
    /// asleep, with why.
    fn wake(&self, id: u64, host: Option<Arc<Authority>>) -> Result<Arc<Workspace>> {
        let (r, _) = self
            .asleep
            .lock()
            .unwrap()
            .remove(&id)
            .ok_or_else(|| err(Code::NotFound, format!("no workspace {id} asleep")))?;
        match self.start(r.clone(), host) {
            Ok(s) => {
                self.hub
                    .broadcast(&json!({"ev": "workspace.changed", "workspace": s.entry()}));
                Ok(s)
            }
            Err(e) => {
                let why = e.to_string();
                self.hub.broadcast(
                    &json!({"ev": "workspace.changed", "workspace": asleep_entry(&r, Some(&why))}),
                );
                self.asleep.lock().unwrap().insert(id, (r, Some(why)));
                Err(e)
            }
        }
    }

    /// Keep the documents' unsaved text of workspace `s`, just made with
    /// `config`, in the editor's recovery store beside the registry, and
    /// bring back what its root left there. A server that keeps no registry
    /// (a test's) keeps none.
    fn start_recovery(&self, s: &Arc<Workspace>, config: &Config) {
        if let Some(registry) = &self.store {
            s.start_recovery(&registry.data_dir, config);
        }
    }

    /// Reach a record's host (or take `host`, already reached), find its
    /// root there and start following it.
    fn start(&self, r: Record, host: Option<Arc<Authority>>) -> Result<Arc<Workspace>> {
        let root = PathBuf::from(&r.root);
        let authority = match host {
            Some(h) => h,
            None => {
                authority::connect_spec(&r.meta.host, self.slow, &self.host_env.for_root(&root))
                    .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?
            }
        };
        if !authority
            .fs()
            .is_dir(root::host(&root).as_host_path())
            .unwrap_or(false)
        {
            fail!(
                NotFound,
                "{} is not a folder on {}",
                r.root,
                HostSpec::of(&r.meta.host).label()
            );
        }
        if matches!(HostSpec::of(&r.meta.host), HostSpec::Container { .. }) {
            check_mounted(&authority, &root)?;
        }
        let ws = Arc::new(Root { root, authority });
        let resume = r.meta.resume.clone();
        let config = self.config_for(&ws.root);
        let s = Workspace::new(
            r.id,
            ws,
            r.trusted,
            r.meta,
            self.hub.clone(),
            &config,
            self.detection(),
        );
        self.start_recovery(&s, &config);
        self.workspaces.lock().unwrap().insert(r.id, s.clone());
        // Its agents take up where they left off (a restricted workspace
        // runs none).
        if r.trusted {
            for cmd in &resume {
                if let Err(e) =
                    s.open_terminal(msg::pty_size(120, 30, 0, 0), None, Some(cmd), Some(cmd))
                {
                    eprintln!("workspace {}: {cmd}: {e}", r.id);
                }
            }
        }
        Ok(s)
    }

    /// The asleep workspace at `root` (as `fs` finds it) on the host the
    /// registry keeps as `host`.
    fn asleep_at(&self, host: &SessionAuthoritySpec, fs: &Fs, root: &Path) -> Option<u64> {
        let canonical = |p: &Path| {
            fs.canonicalize(root::host(p).as_host_path())
                .map(PathBuf::from)
                .unwrap_or_else(|_| p.to_path_buf())
        };
        let root = canonical(root);
        self.asleep
            .lock()
            .unwrap()
            .iter()
            .find(|(_, (r, _))| r.meta.host == *host && canonical(Path::new(&r.root)) == root)
            .map(|(id, _)| *id)
    }

    /// Open a workspace: reach its host, find its root there (`~` is the
    /// home folder there; a relative path is resolved by the host's
    /// filesystem, from where the server, or the remote agent, runs), make
    /// its git worktree when asked, and start following it. A folder already
    /// open on the same host is that workspace (as it is: its trust is not
    /// changed). With an agent, a terminal running it is opened in the
    /// workspace, which must be trusted.
    pub fn open(&self, o: &Open) -> Result<(Arc<Workspace>, Option<u64>)> {
        if o.agent.is_some() && !o.trusted {
            fail!(
                Untrusted,
                "an agent runs in a trusted workspace: trust it to start one"
            );
        }
        if o.worktree.is_some() && !o.trusted {
            fail!(
                Untrusted,
                "making a worktree runs git: trust the workspace to make one"
            );
        }
        self.check_folder(o.folder)?;
        let mut authority = authority::connect(&o.host, None, self.slow, &self.host_env)
            .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?;
        let fs = authority.fs();
        if o.root.trim().is_empty() {
            fail!(BadRequest, "no folder to open");
        }
        let given = under_home(&PathBuf::from(fs.home_dir()?), o.root);
        let mut root: PathBuf = fs
            .canonicalize(root::host(&given).as_host_path())
            .map(PathBuf::from)
            .map_err(|e| err(Code::NotFound, format!("{}: {e}", given.display())))?;
        if !fs.is_dir(root::host(&root).as_host_path()).unwrap_or(false) {
            fail!(BadRequest, "{} is not a folder", root.display());
        }
        let worktree = match &o.worktree {
            Some(plan) => {
                let (dir, wt) = make_worktree(&authority, &fs, &root, plan)?;
                root = dir;
                Some(wt)
            }
            None => None,
        };
        if o.host == HostSpec::Local {
            // Its own trust and environment, now that its folder is known,
            // as an editor window there gets: trusting it trusts it alone.
            authority = Arc::new(authority::Authority::local_with(
                &self.host_env.for_root(&root),
            ));
        }
        if matches!(o.host, HostSpec::Container { .. }) {
            // Its programs and terminals run at the folder, now known.
            authority = authority::connect(&o.host, Some(&root), self.slow, &self.host_env)
                .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?;
            check_mounted(&authority, &root)?;
        }
        // How the registry keeps the host: none for the agent here.
        let kept = o
            .host
            .spec(Some(&root))
            .map_err(|e| err(Code::BadRequest, e.to_string()))?;
        if kept.is_some() {
            self.load(Some(&root));
        }
        let _joining = self.joining.lock().unwrap();
        let same = self.open_at(&authority.name(), &authority.fs(), &root);
        let asleep = match (&same, &kept) {
            (None, Some(host)) => self.asleep_at(host, &authority.fs(), &root),
            _ => None,
        };
        let (session, added) = match (same, asleep) {
            (Some(s), _) => {
                // A workspace an editor window brought is the registry's
                // too from now on: it stays when the window goes.
                if kept.is_some() && self.adopted.lock().unwrap().remove(&s.id) {
                    self.keep_workspace(&s);
                }
                (s, false)
            }
            (None, Some(id)) => (self.wake(id, Some(authority))?, false),
            (None, None) => {
                let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
                let mut meta = Meta::new(kept.clone().unwrap_or_default());
                meta.name = o.name.filter(|n| !n.trim().is_empty()).map(str::to_string);
                meta.folder = o.folder.to_string();
                meta.worktree = worktree;
                let ws = Arc::new(Root { root, authority });
                let config = self.config_for(&ws.root);
                let s = Workspace::new(
                    id,
                    ws,
                    o.trusted,
                    meta,
                    self.hub.clone(),
                    &config,
                    self.detection(),
                );
                self.start_recovery(&s, &config);
                if kept.is_none() {
                    self.adopted.lock().unwrap().insert(id);
                }
                self.workspaces.lock().unwrap().insert(id, s.clone());
                (s, true)
            }
        };
        self.held.lock().unwrap().insert(session.id);
        drop(_joining);
        if added {
            self.hub
                .broadcast(&json!({"ev": "workspace.added", "workspace": session.entry()}));
            self.keep_workspace(&session);
        }
        let agent = match o.agent {
            Some(cmd) => Some(session.open_terminal(
                msg::pty_size(120, 30, 0, 0),
                None,
                Some(cmd),
                o.agent_resume,
            )?),
            None => None,
        };
        Ok((session, agent))
    }

    /// The open workspace at `root` on the host named `host`, whose
    /// filesystem is `fs`: the same folder however its path is written
    /// (a link to it, a trailing separator).
    fn open_at(&self, host: &str, fs: &Fs, root: &Path) -> Option<Arc<Workspace>> {
        let canonical = |fs: &Fs, p: &Path| {
            fs.canonicalize(root::host(p).as_host_path())
                .map(PathBuf::from)
                .unwrap_or_else(|_| p.to_path_buf())
        };
        let root = canonical(fs, root);
        let on_host: Vec<Arc<Workspace>> = self
            .workspaces
            .lock()
            .unwrap()
            .values()
            .filter(|s| s.ws.authority.name() == host)
            .cloned()
            .collect();
        on_host
            .into_iter()
            .find(|s| canonical(&s.ws.authority.fs(), &s.ws.root) == root)
    }

    /// The workspace at `root` on `host`, a backend an editor window already
    /// reached (this machine, an SSH connection, a container): the window
    /// is a client of it from now on, and lets it go with
    /// [`Self::release`]. One already open there (a browser's, another
    /// window's) is that workspace, so they share its documents, and the
    /// window's own backend is not needed. The window's workspace in the
    /// registry, `stable_id`, asleep, is started on the window's backend. A
    /// new one is configured as `config` (none: as the editor loads it for
    /// the folder) and is not kept in the registry: it goes when its last
    /// window does.
    pub fn adopt(
        &self,
        host: Arc<Authority>,
        root: PathBuf,
        stable_id: Option<&str>,
        config: Option<&Config>,
    ) -> Arc<Workspace> {
        if stable_id.is_some() {
            self.load(Some(&root));
        }
        let _joining = self.joining.lock().unwrap();
        if let Some(session) = self.open_at(&host.name(), &host.fs(), &root) {
            *self.windows.lock().unwrap().entry(session.id).or_default() += 1;
            return session;
        }
        let asleep = stable_id.and_then(|sid| {
            self.asleep
                .lock()
                .unwrap()
                .iter()
                .find(|(_, (r, _))| r.meta.stable_id == sid)
                .map(|(id, _)| *id)
        });
        if let Some(id) = asleep {
            match self.wake(id, Some(host.clone())) {
                Ok(session) => {
                    *self.windows.lock().unwrap().entry(id).or_default() += 1;
                    return session;
                }
                Err(e) => tracing::warn!("workspace {id}: not started for its window: {e:#}"),
            }
        }
        let config = match config {
            Some(c) => {
                crate::workspace_server::host::languages::configure(c);
                Arc::new(c.clone())
            }
            None => self.config_for(&root),
        };
        let ws = Arc::new(Root {
            root,
            authority: host,
        });
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let mut meta = Meta::new(SessionAuthoritySpec::Local);
        if let Some(sid) = stable_id {
            meta.stable_id = sid.to_string();
        }
        // Trusted here: the host's trust, the window's, decides
        // (`Workspace::trusted`).
        let session = Workspace::new(
            id,
            ws,
            true,
            meta,
            self.hub.clone(),
            &config,
            self.detection(),
        );
        self.start_recovery(&session, &config);
        self.adopted.lock().unwrap().insert(id);
        *self.windows.lock().unwrap().entry(id).or_default() += 1;
        self.workspaces.lock().unwrap().insert(id, session.clone());
        drop(_joining);
        self.hub
            .broadcast(&json!({"ev": "workspace.added", "workspace": session.entry()}));
        session
    }

    /// A window that was a client of workspace `id` ([`Self::adopt`]) is
    /// gone. When it was the last, and no client of the server asked for
    /// the workspace, what it ran there stops and its documents are
    /// forgotten: one the registry keeps goes back to sleep, listed still.
    pub fn release(&self, id: u64) {
        let _joining = self.joining.lock().unwrap();
        {
            let mut windows = self.windows.lock().unwrap();
            let Some(n) = windows.get_mut(&id) else {
                return;
            };
            *n -= 1;
            if *n > 0 {
                return;
            }
            windows.remove(&id);
        }
        if self.held.lock().unwrap().contains(&id) {
            // Its clients now are the server's own: it keeps their
            // documents' recovery on its own clock again.
            if let Some(session) = self.workspace(id) {
                session.unpace_recovery();
            }
            return;
        }
        let Some(session) = self.workspaces.lock().unwrap().remove(&id) else {
            return;
        };
        if self.adopted.lock().unwrap().remove(&id) {
            session.shutdown();
            self.hub
                .broadcast(&json!({"ev": "workspace.removed", "workspace": id}));
            return;
        }
        let record = session.record();
        if let Some(registry) = &self.store {
            record.keep_state(registry);
        }
        session.shutdown();
        self.hub.broadcast(
            &json!({"ev": "workspace.changed", "workspace": asleep_entry(&record, None)}),
        );
        self.asleep.lock().unwrap().insert(id, (record, None));
    }

    /// Close a workspace: stop everything it runs on its host and forget
    /// its documents. Refused while it holds unsaved documents, unless
    /// `discard`. With `remove_worktree`, its git worktree is removed too
    /// (its branch stays). Clients viewing it are told
    /// (`workspace.removed`) and can do nothing more there. A workspace that
    /// could not be opened again is dismissed.
    pub fn close(&self, id: u64, discard: bool, remove_worktree: bool) -> Result<()> {
        let asleep = self.asleep.lock().unwrap().remove(&id);
        if let Some((r, _)) = asleep {
            if let Some(registry) = &self.store {
                registry.remove(Path::new(&r.root), &r.meta.stable_id);
            }
            self.hub
                .broadcast(&json!({"ev": "workspace.removed", "workspace": id}));
            return Ok(());
        }
        let session = self
            .workspace(id)
            .ok_or_else(|| err(Code::NotFound, format!("no workspace {id}")))?;
        if self.windows.lock().unwrap().contains_key(&id) {
            fail!(
                Failed,
                "{} is open in an editor window: close it there",
                session.name()
            );
        }
        let unsaved = session.modified();
        if unsaved > 0 && !discard {
            fail!(
                Unsaved,
                "{} has {unsaved} unsaved document{}",
                session.name(),
                if unsaved == 1 { "" } else { "s" }
            );
        }
        let worktree = session.meta().worktree;
        if remove_worktree && worktree.is_none() {
            fail!(BadRequest, "{} is not a worktree", session.name());
        }
        self.workspaces.lock().unwrap().remove(&id);
        self.held.lock().unwrap().remove(&id);
        if discard {
            session.discard_recovery();
        }
        session.shutdown();
        let kept = !self.adopted.lock().unwrap().remove(&id);
        if let (true, Some(registry)) = (kept, &self.store) {
            registry.remove(&session.ws.root, &session.meta().stable_id);
        }
        self.hub
            .broadcast(&json!({"ev": "workspace.removed", "workspace": id}));
        if let (true, Some(wt)) = (remove_worktree, worktree) {
            let root = session.ws.root.to_string_lossy().into_owned();
            git(
                &session.ws.authority,
                &["-C", &wt.repo, "worktree", "remove", "--force", &root],
                Path::new(&wt.repo),
            )?;
        }
        Ok(())
    }

    /// The id of the open workspace `stable_id`.
    pub fn workspace_id_of(&self, stable_id: &str) -> Option<u64> {
        self.workspaces
            .lock()
            .unwrap()
            .values()
            .find(|s| s.meta().stable_id == stable_id)
            .map(|s| s.id)
    }

    /// An editor window saved its workspace `stable_id` in the registry,
    /// named `label`: the registry keeps it from now on (it stays listed
    /// when the window goes), under the window's name, with the server's
    /// state of it written beside the window's layout.
    pub fn window_saved(&self, stable_id: &str, label: Option<&str>) {
        let session = self
            .workspaces
            .lock()
            .unwrap()
            .values()
            .find(|s| s.meta().stable_id == stable_id)
            .cloned();
        let Some(s) = session else {
            return;
        };
        let name = label
            .map(str::trim)
            .filter(|l| !l.is_empty())
            .map(str::to_string);
        let renamed = s.meta().name != name;
        if renamed {
            s.edit_meta(|m| m.name = name);
        }
        let adopted = self.adopted.lock().unwrap().remove(&s.id);
        if adopted {
            self.keep_workspace_state(&s);
        }
        if renamed || adopted {
            self.hub
                .broadcast(&json!({"ev": "workspace.changed", "workspace": s.entry()}));
        }
    }

    /// Forget every workspace kept at `root` on this machine that is not
    /// started: they are no longer listed (clients are told), and the
    /// registry's files for the folder go.
    pub fn forget(&self, root: &Path) -> Result<()> {
        let key = registry::canonical_key(root);
        let gone: Vec<u64> = {
            let mut asleep = self.asleep.lock().unwrap();
            let ids: Vec<u64> = asleep
                .iter()
                .filter(|(_, (r, _))| {
                    !r.meta.host.is_remote() && registry::canonical_key(Path::new(&r.root)) == key
                })
                .map(|(id, _)| *id)
                .collect();
            for id in &ids {
                asleep.remove(id);
            }
            ids
        };
        for id in gone {
            self.hub
                .broadcast(&json!({"ev": "workspace.removed", "workspace": id}));
        }
        if let Some(registry) = &self.store {
            registry
                .remove_root(root)
                .map_err(|e| err(Code::Failed, format!("{e:#}")))?;
        }
        Ok(())
    }

    /// Open again a workspace that could not be.
    fn retry(&self, id: u64) -> Result<Value> {
        let s = self.wake(id, None)?;
        self.held.lock().unwrap().insert(id);
        Ok(s.entry())
    }

    /// A workspace's name, folder or pin.
    fn set(&self, r: msg::WorkspaceSet) -> Result<Value> {
        let id = r.workspace;
        if let Some(folder) = &r.folder {
            self.check_folder(folder)?;
        }
        let edit = |meta: &mut Meta| {
            if let Some(n) = &r.name {
                meta.name = n
                    .as_deref()
                    .map(str::trim)
                    .filter(|n| !n.is_empty())
                    .map(str::to_string);
            }
            if let Some(f) = &r.folder {
                meta.folder = f.clone();
            }
            if let Some(p) = r.pinned {
                meta.pinned = p;
            }
        };
        // Its name is written when it is what changed.
        let named = r.name.is_some();
        let entry = match self.workspace(id) {
            Some(s) => {
                s.edit_meta(edit);
                if named {
                    self.keep_workspace(&s);
                } else {
                    self.keep_workspace_state(&s);
                }
                s.entry()
            }
            None => {
                let mut asleep = self.asleep.lock().unwrap();
                let (r, why) = asleep
                    .get_mut(&id)
                    .ok_or_else(|| err(Code::NotFound, format!("no workspace {id}")))?;
                edit(&mut r.meta);
                match (&self.store, named) {
                    (Some(registry), true) => r.keep(registry),
                    (Some(registry), false) => r.keep_state(registry),
                    (None, _) => {}
                }
                asleep_entry(r, why.as_deref())
            }
        };
        self.hub
            .broadcast(&json!({"ev": "workspace.changed", "workspace": entry}));
        Ok(entry)
    }

    fn check_folder(&self, folder: &str) -> Result<()> {
        if !folder.is_empty() && !self.folders.lock().unwrap().iter().any(|f| f == folder) {
            fail!(NotFound, "no folder {folder}");
        }
        Ok(())
    }

    /// Change the folders: `create` one (and its parents), `rename` one
    /// (its subfolders and workspaces follow), `delete` one (its
    /// subfolders and workspaces move up to its parent).
    fn folder(&self, op: Folder) -> Result<Value> {
        let clean = |p: &str| -> Result<String> {
            let parts: Vec<&str> = p.split('/').map(str::trim).collect();
            if parts.iter().any(|x| x.is_empty()) {
                fail!(BadRequest, "a folder's name can't be empty");
            }
            Ok(parts.join("/"))
        };
        // Where a folder path lands when `from` becomes `to`.
        let moved = |p: &str, from: &str, to: &str| -> Option<String> {
            if p == from {
                Some(to.to_string())
            } else {
                p.strip_prefix(&format!("{from}/")).map(|rest| {
                    if to.is_empty() {
                        rest.to_string()
                    } else {
                        format!("{to}/{rest}")
                    }
                })
            }
        };
        let (from, to) = {
            let mut folders = self.folders.lock().unwrap();
            match op {
                Folder::Create(path) => {
                    let path = clean(&path)?;
                    let mut at = String::new();
                    for part in path.split('/') {
                        at = if at.is_empty() {
                            part.into()
                        } else {
                            format!("{at}/{part}")
                        };
                        if !folders.contains(&at) {
                            folders.push(at.clone());
                        }
                    }
                    (None, None)
                }
                Folder::Rename(from, to) => {
                    let to = clean(&to)?;
                    if !folders.contains(&from) {
                        fail!(NotFound, "no folder {from}");
                    }
                    if folders.contains(&to) {
                        fail!(Exists, "{to} exists");
                    }
                    for f in folders.iter_mut() {
                        if let Some(n) = moved(f, &from, &to) {
                            *f = n;
                        }
                    }
                    (Some(from), Some(to))
                }
                Folder::Delete(from) => {
                    if !folders.contains(&from) {
                        fail!(NotFound, "no folder {from}");
                    }
                    let parent = from
                        .rsplit_once('/')
                        .map(|(p, _)| p)
                        .unwrap_or("")
                        .to_string();
                    folders.retain(|f| f != &from);
                    for f in folders.iter_mut() {
                        if let Some(n) = moved(f, &from, &parent) {
                            *f = n;
                        }
                    }
                    let mut seen = std::collections::HashSet::new();
                    folders.retain(|f| seen.insert(f.clone()));
                    (Some(from), Some(parent))
                }
            }
        };
        if let (Some(from), Some(to)) = (from, to) {
            let sessions: Vec<Arc<Workspace>> =
                self.workspaces.lock().unwrap().values().cloned().collect();
            for s in sessions {
                let f = s.meta().folder;
                if let Some(n) = moved(&f, &from, &to) {
                    s.edit_meta(|meta| meta.folder = n);
                    self.keep_workspace_state(&s);
                    self.hub
                        .broadcast(&json!({"ev": "workspace.changed", "workspace": s.entry()}));
                }
            }
            for (r, why) in self.asleep.lock().unwrap().values_mut() {
                if let Some(n) = moved(&r.meta.folder, &from, &to) {
                    r.meta.folder = n;
                    if let Some(registry) = &self.store {
                        r.keep_state(registry);
                    }
                    self.hub.broadcast(
                        &json!({"ev": "workspace.changed", "workspace": asleep_entry(r, why.as_deref())}),
                    );
                }
            }
        }
        let folders = self.folders();
        self.hub
            .broadcast(&json!({"ev": "orchestrator.folders", "folders": folders}));
        self.keep_dock();
        Ok(json!({ "folders": folders }))
    }

    /// The session `client` views, for an operation on it.
    fn viewed(&self, client: u64) -> Result<Arc<Workspace>> {
        match self.hub.workspace_of(client)? {
            None => fail!(NotFound, "no workspace: open one"),
            Some(id) => self
                .workspace(id)
                .ok_or_else(|| err(Code::NotFound, format!("workspace {id} was closed"))),
        }
    }

    /// `hello`: a new client, viewing the workspace asked for, or the first
    /// one; none when it was closed (the client offers the others). The
    /// one request made before the client has an id.
    pub fn hello(&self, m: &Value) -> Value {
        // A malformed hello views the first workspace, as one naming none.
        let hello: msg::Hello = serde_json::from_value(m.clone()).unwrap_or_default();
        // One asleep starts for the client to view it (one that cannot be
        // started is not viewed: the client offers the others).
        let session = match hello.workspace {
            Some(id) => self.workspace(id).or_else(|| self.wake(id, None).ok()),
            None => self.workspaces.lock().unwrap().values().next().cloned(),
        };
        if let Some(s) = &session {
            self.held.lock().unwrap().insert(s.id);
        }
        let id = self.hub.register(session.as_ref().map(|s| s.id));
        json!({
            "client": id,
            "ordered": msg::ORDERED,
            "workspace": session.map(|s| s.hello()),
            "workspaces": self.list(),
            "folders": self.folders(),
            "machines": self.all_machines(),
        })
    }

    /// Request `op` of client `client` (every request but `hello`).
    pub fn dispatch(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        // Blank text is no text.
        let text = |t: &Option<String>| {
            t.as_deref()
                .filter(|c| !c.trim().is_empty())
                .map(str::to_string)
        };
        Ok(match op {
            "machine.list" => {
                self.known(client)?;
                let _: msg::MachineList = args(op, m)?;
                json!(msg::Machines {
                    machines: self.all_machines().into_iter().map(|m| json!(m)).collect()
                })
            }
            "machine.add" => {
                self.known(client)?;
                let r: msg::MachineAdd = args(op, m)?;
                let machine: Machine = serde_json::from_value(r.machine)
                    .map_err(|e| err(Code::BadRequest, format!("machine: {e}")))?;
                json!(msg::Machines {
                    machines: self
                        .add_machine(machine)?
                        .into_iter()
                        .map(|m| json!(m))
                        .collect()
                })
            }
            "machine.remove" => {
                self.known(client)?;
                let r: msg::MachineRemove = args(op, m)?;
                json!(msg::Machines {
                    machines: self
                        .remove_machine(&r.name)
                        .into_iter()
                        .map(|m| json!(m))
                        .collect()
                })
            }
            "machine.git" => {
                self.known(client)?;
                let r: msg::MachineGit = args(op, m)?;
                self.git_of(&r.host.unwrap_or(HostSpec::Local), &r.path)?
            }
            "machine.browse" => {
                self.known(client)?;
                let r: msg::MachineBrowse = args(op, m)?;
                self.browse(&r.host.unwrap_or(HostSpec::Local), &r.path)?
            }
            "workspace.open" => {
                self.known(client)?;
                let r: msg::WorkspaceOpen = args(op, m)?;
                let worktree = r.worktree.as_ref().map(|w| WorktreePlan {
                    branch: w.branch.as_deref().filter(|b| !b.trim().is_empty()),
                    base: w.base.as_deref().filter(|b| !b.trim().is_empty()),
                });
                let (agent, agent_resume, name) =
                    (text(&r.agent), text(&r.agent_resume), text(&r.name));
                let (session, agent) = self.open(&Open {
                    host: r.host.clone().unwrap_or(HostSpec::Local),
                    root: &r.root,
                    trusted: r.trusted,
                    agent: agent.as_deref(),
                    agent_resume: agent_resume.as_deref(),
                    worktree,
                    name: name.as_deref(),
                    folder: &r.folder,
                })?;
                // The entry is the dock's whole record of it.
                json!({ "workspace": session.entry(), "agent": agent })
            }
            "workspace.close" => {
                self.known(client)?;
                let r: msg::WorkspaceClose = args(op, m)?;
                self.close(r.workspace, r.discard, r.remove_worktree)?;
                json!(msg::Empty {})
            }
            "workspace.list" => {
                self.known(client)?;
                let _: msg::WorkspaceList = args(op, m)?;
                json!({ "workspaces": self.list(), "folders": self.folders() })
            }
            "workspace.retry" => {
                self.known(client)?;
                let r: msg::WorkspaceRetry = args(op, m)?;
                json!({ "workspace": self.retry(r.workspace)? })
            }
            "workspace.set" => {
                self.known(client)?;
                let r: msg::WorkspaceSet = args(op, m)?;
                json!({ "workspace": self.set(r)? })
            }
            "agents.scan" => {
                // Agent sessions run outside the editor on a host
                // (default: this machine), to import as workspaces.
                self.known(client)?;
                let r: msg::AgentsScan = args(op, m)?;
                let host = r.host.unwrap_or(HostSpec::Local);
                let authority = authority::connect(&host, None, self.slow, &self.host_env)
                    .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?;
                let fs = authority.fs();
                let home = PathBuf::from(fs.home_dir()?);
                json!({ "sessions": crate::workspace_server::host::agents::scan(&fs, &home) })
            }
            "folder.create" => {
                self.known(client)?;
                let r: msg::FolderCreate = args(op, m)?;
                self.folder(Folder::Create(r.path))?
            }
            "folder.rename" => {
                self.known(client)?;
                let r: msg::FolderRename = args(op, m)?;
                self.folder(Folder::Rename(r.from, r.to))?
            }
            "folder.delete" => {
                self.known(client)?;
                let r: msg::FolderDelete = args(op, m)?;
                self.folder(Folder::Delete(r.path))?
            }
            // Skins and themes: a user's own come from the viewed
            // workspace's host; without one, the built-in ones.
            "skin.list" | "theme.list" | "theme.get" => {
                self.known(client)?;
                let session = self.viewed(client).ok();
                let ws = session.as_ref().map(|s| &*s.ws);
                match op {
                    "skin.list" => {
                        let _: msg::SkinList = args(op, m)?;
                        crate::workspace_server::host::skins::list(ws)
                    }
                    "theme.list" => {
                        let _: msg::ThemeList = args(op, m)?;
                        crate::workspace_server::host::themes::list(ws)
                    }
                    _ => {
                        let r: msg::ThemeGet = args(op, m)?;
                        crate::workspace_server::host::themes::get(ws, &r.key)?
                    }
                }
            }
            // The editor's keymap and settings, for the client's workspace
            // (or the server's folder, viewing none).
            "keymap.get"
            | "settings.get"
            | "settings.set"
            | "config.get"
            | "config.set"
            | "config.declare"
            | "status.register"
            | "config.indentation"
            | "config.save"
            | "settings.pages"
            | "settings.entry"
            | "settings.entry_save"
            | "settings.save" => {
                self.known(client)?;
                self.editor_settings(client, op, m)?
            }
            "release.notes" => {
                let _: msg::ReleaseNotesGet = args(op, m)?;
                serde_json::to_value(msg::ReleaseNotes {
                    notes: crate::release_notes::latest().map(|(version, markdown)| {
                        fresh_core::api::ReleaseNotes {
                            version: version.to_string(),
                            markdown: markdown.to_string(),
                        }
                    }),
                })?
            }
            "help.manual" => {
                let _: msg::HelpManualGet = args(op, m)?;
                serde_json::to_value(crate::workspace_server::host::help::manual())?
            }
            "language.of_name" => {
                self.known(client)?;
                let r: msg::LanguageOfName = args(op, m)?;
                let found = crate::workspace_server::host::languages::of_virtual_name(&r.name);
                serde_json::to_value(msg::NamedLanguage {
                    syntax: found.as_ref().and_then(|l| l.syntax.clone()),
                    language: found.map(|l| l.id),
                })?
            }
            "i18n.strings" => {
                self.known(client)?;
                let r: msg::I18nStrings = args(op, m)?;
                crate::i18n::embedded::ensure_registered();
                let locale = fresh_i18n::locale();
                serde_json::to_value(msg::Strings {
                    strings: fresh_i18n::strings_under(&locale, &r.prefix)
                        .into_iter()
                        .map(|(k, v)| (k.to_string(), v.to_string()))
                        .collect(),
                })?
            }
            "keys.parse" => {
                self.known(client)?;
                let r: msg::KeysParse = args(op, m)?;
                json!(crate::workspace_server::host::settings::parse_keys(&r.keys))
            }
            // The editor's plugins, as its configuration for the client's
            // workspace enables them.
            "plugins.list" => {
                self.known(client)?;
                let r: msg::PluginsList = args(op, m)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                let config = self.config_for(&self.config_root(client));
                serde_json::to_value(crate::workspace_server::host::plugins::list(
                    &dirs,
                    &config,
                    r.file_launch,
                ))?
            }
            "chrome.dock_open" => {
                self.known(client)?;
                let r: msg::ChromeDockOpen = args(op, m)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's data folder cannot be found");
                };
                crate::app::chrome::dock::remember_dock_open(
                    &fresh_editor_core::model::filesystem::StdFileSystem,
                    &dirs.data_dir,
                    r.open,
                );
                json!(msg::Empty {})
            }
            // A picture a program draws (a plugin's `captureProgramImage`),
            // under the editor's configuration for the client's workspace.
            "image.capture" => {
                let r: msg::ImageCapture = args(op, m)?;
                let viewed = self.viewed(client)?;
                let config = self.config_for(&viewed.ws.root);
                json!(crate::workspace_server::host::images::capture(
                    &viewed, &config, r
                )?)
            }
            // The plugins' window state, kept with the client's workspace
            // in its file, where the editor's windows keep theirs.
            "window_state.get" | "window_state.set" => {
                self.known(client)?;
                let viewed = self.viewed(client)?;
                let Some(store) = &self.store else {
                    fail!(
                        Unsupported,
                        "this server keeps no workspaces: a plugin's window state has nowhere to be kept"
                    );
                };
                let failed = |e: anyhow::Error| err(Code::Failed, format!("{e:#}"));
                if op == "window_state.get" {
                    let _: msg::WindowStateGet = args(op, m)?;
                    let root = viewed.ws.root.clone();
                    let stable_id = viewed.meta().stable_id;
                    json!(msg::WindowState {
                        state: store.plugin_state(&root, &stable_id).map_err(failed)?
                    })
                } else {
                    let r: msg::WindowStateSet = args(op, m)?;
                    // Another window's (`setWindowState`'s `windowId`): that
                    // workspace's, kept as its own window keeps it.
                    let session = match r.workspace {
                        None => viewed,
                        Some(id) => self.workspace(id).ok_or_else(|| {
                            err(Code::NotFound, format!("no workspace {id} is open"))
                        })?,
                    };
                    let root = session.ws.root.clone();
                    let stable_id = session.meta().stable_id;
                    store
                        .set_plugin_state(&root, &stable_id, r.plugin, r.key, r.value)
                        .map_err(failed)?;
                    json!(msg::Empty {})
                }
            }
            // A document's view state, kept where and as the editor keeps
            // it: a file's per file, an untitled one's by its recovery
            // entry (`view_state.rs`).
            "view_state.get" | "view_state.set" => {
                self.known(client)?;
                let viewed = self.viewed(client)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's data folder cannot be found");
                };
                let config = self.config_for(&viewed.ws.root);
                let ephemeral = &config.editor.ephemeral_file_patterns;
                if op == "view_state.get" {
                    let r: msg::ViewStateGet = args(op, m)?;
                    let state = viewed.view_state(r.doc, &dirs.data_dir, ephemeral)?;
                    json!(msg::ViewState { state })
                } else {
                    let r: msg::ViewStateSet = args(op, m)?;
                    viewed.keep_view_state(r.doc, &dirs.data_dir, ephemeral, r.state)?;
                    json!(msg::Empty {})
                }
            }
            // The plugins' global state, in the editor's data folder, read
            // and written by the editor's own code (the files every editor
            // on the machine shares).
            "global_state.get" | "global_state.set" => {
                self.known(client)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's data folder cannot be found");
                };
                let fs = crate::model::filesystem::StdFileSystem;
                if op == "global_state.get" {
                    let _: msg::GlobalStateGet = args(op, m)?;
                    json!(msg::GlobalState {
                        state: crate::app::plugin_global_state::read_persisted_plugin_state(
                            &fs,
                            &dirs.data_dir,
                            &dirs.data_dir,
                        ),
                    })
                } else {
                    let r: msg::GlobalStateSet = args(op, m)?;
                    crate::app::plugin_global_state::write_plugin_state_keys(
                        &fs,
                        &dirs.data_dir,
                        &r.plugin,
                        [(r.key, r.value)],
                    )
                    .map_err(|e| err(Code::Failed, e))?;
                    json!(msg::Empty {})
                }
            }
            // A terminal in a workspace the client does not view.
            "term.open" if m.get("workspace").is_some_and(|w| !w.is_null()) => {
                self.known(client)?;
                let r: msg::TermOpen = args(op, m)?;
                let id = r.workspace.unwrap_or_default();
                let w = self.workspaces.lock().unwrap().get(&id).cloned();
                w.ok_or_else(|| err(Code::NotFound, format!("no workspace {id}")))?
                    .dispatch(client, op, m)?
            }
            // Seeing a workspace the client does not view.
            "workspace.seen" if m.get("workspace").is_some_and(|w| !w.is_null()) => {
                self.known(client)?;
                let r: msg::WorkspaceSeen = args(op, m)?;
                let id = r.workspace.unwrap_or_default();
                let w = self.workspaces.lock().unwrap().get(&id).cloned();
                w.ok_or_else(|| err(Code::NotFound, format!("no workspace {id}")))?
                    .seen();
                json!(msg::Empty {})
            }
            "workspace.forget" => {
                self.known(client)?;
                let r: msg::WorkspaceForget = args(op, m)?;
                self.forget(Path::new(&r.root))?;
                json!(msg::Empty {})
            }
            "workspace.signal" => {
                self.known(client)?;
                let r: msg::WorkspaceSignal = args(op, m)?;
                let w = self.workspaces.lock().unwrap().get(&r.workspace).cloned();
                let w =
                    w.ok_or_else(|| err(Code::NotFound, format!("no workspace {}", r.workspace)))?;
                let signalled = w
                    .signal(&r.signal)
                    .map_err(|e| err(Code::BadRequest, format!("{e:#}")))?;
                json!(msg::Signalled { signalled })
            }
            "detection.load" => {
                self.known(client)?;
                let r: msg::DetectionLoad = args(op, m)?;
                let hub = self.hub.clone();
                self.detection().load(r.url.as_deref(), move |report| {
                    let mut ev = report;
                    ev["ev"] = json!("detection.rules");
                    hub.broadcast(&ev);
                })
            }
            // An environment variable of the server's, as the editor's
            // plugins read theirs (`getEnv`).
            "env.get" => {
                self.known(client)?;
                let r: msg::EnvGet = args(op, m)?;
                json!(msg::EnvValue {
                    value: std::env::var(&r.name).ok()
                })
            }
            // The plugins' namespaced state, in the editor's data folder,
            // read and written by the editor's own store.
            "plugin_state.get" | "plugin_state.set" => {
                self.known(client)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's data folder cannot be found");
                };
                let store = crate::services::plugins::owned_store::OwnedStore::new(
                    dirs.config_dir.clone(),
                    dirs.data_dir.clone(),
                );
                if op == "plugin_state.get" {
                    let _: msg::PluginStateGet = args(op, m)?;
                    let state = store
                        .state_namespaces()
                        .into_iter()
                        .map(|ns| {
                            let entries = store
                                .state_keys(&ns)
                                .into_iter()
                                .filter_map(|k| store.state_get(&ns, &k).map(|v| (k, v)))
                                .collect();
                            (ns, entries)
                        })
                        .collect();
                    json!(msg::PluginState { state })
                } else {
                    let r: msg::PluginStateSet = args(op, m)?;
                    let ok = match &r.value {
                        Some(v) => store.state_set(&r.namespace, &r.key, v),
                        None => store.state_delete(&r.namespace, &r.key),
                    };
                    json!(msg::PluginStateSetDone { ok })
                }
            }
            // Composite buffers (a plugin's side-by-side diff), aligned and
            // navigated by the editor's own composite code, with the keymap
            // of the editor's configuration for the client's workspace.
            "composite.create" | "composite.view" | "composite.source" | "composite.align" => {
                self.known(client)?;
                self.composite_op(client, op, m)?
            }
            "composite.close" => {
                let r: msg::CompositeClose = args(op, m)?;
                self.composites.close(client, r.composite);
                json!(msg::Empty {})
            }
            // The gutter of a diff stream (`setBufferDiffGutter`).
            "diff.gutter" => {
                let r: msg::DiffGutter = args(op, m)?;
                json!(crate::workspace_server::host::composites::diff_gutter(
                    &r.text
                ))
            }
            // A plugin's staging directories, in the editor's configuration
            // folder, made and removed by the editor's own store.
            "scratch.create" => {
                self.known(client)?;
                let r: msg::ScratchCreate = args(op, m)?;
                json!(self
                    .scratch
                    .create(client, &r.label, || self.directories())?)
            }
            "scratch.discard" => {
                let r: msg::ScratchDiscard = args(op, m)?;
                json!(msg::Discarded {
                    discarded: self.scratch.discard(client, &r.token),
                })
            }
            // A plugin's file-explorer decorations and slots, kept for the
            // client, and its explorer's rows resolved with them.
            "explorer.decorations" => {
                let r: msg::ExplorerDecorations = args(op, m)?;
                let s = self.viewed(client)?;
                self.explorers.decorations(
                    client,
                    &s.ws.fs(),
                    &s.ws.root,
                    r.namespace,
                    r.decorations,
                );
                json!(msg::Empty {})
            }
            "explorer.slots" => {
                let r: msg::ExplorerSlots = args(op, m)?;
                let s = self.viewed(client)?;
                self.explorers
                    .slots(client, &s.ws.fs(), &s.ws.root, r.namespace, r.slots);
                json!(msg::Empty {})
            }
            "explorer.rows" => {
                let r: msg::ExplorerRows = args(op, m)?;
                let s = self.viewed(client)?;
                let mut theme =
                    crate::workspace_server::host::themes::resolved(Some(&*s.ws), &r.theme)?;
                let config = self.config_for(&self.config_root(client));
                theme.chrome.use_nerd_font(config.editor.nerd_font_icons);
                json!(self
                    .explorers
                    .rows(client, &s.ws.fs(), &s.ws.root, &theme, r))
            }
            _ => self.viewed(client)?.dispatch(client, op, m)?,
        })
    }

    /// A `composite.*` operation on the client's composites, whose panes
    /// read documents of the workspace it views as they are now.
    fn composite_op(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        let session = self.viewed(client).ok();
        let docs =
            |doc: u64, f: &mut dyn FnMut(&mut crate::model::buffer::TextBuffer)| match &session {
                Some(s) => s.with_doc_mut(doc, f),
                None => fail!(NotFound, "no workspace: no document {doc}"),
            };
        let c = &self.composites;
        Ok(match op {
            "composite.create" => {
                let config = self.config_for(&self.config_root(client));
                let composite = c.create(client, args(op, m)?, config.editor.tab_size, &docs)?;
                json!(msg::CompositeId { composite })
            }
            "composite.view" => {
                let keys = || {
                    let config = self.config_for(&self.config_root(client));
                    crate::input::keybindings::KeybindingResolver::new(&config)
                };
                serde_json::to_value(c.view(client, args(op, m)?, keys, &docs)?)?
            }
            "composite.source" => {
                c.set_source(client, args(op, m)?)?;
                json!(msg::Empty {})
            }
            "composite.align" => {
                c.align(client, args(op, m)?, &docs)?;
                json!(msg::Empty {})
            }
            _ => fail!(UnknownOp, "unknown op {op}"),
        })
    }

    fn known(&self, client: u64) -> Result<()> {
        self.hub.workspace_of(client).map(|_| ())
    }

    /// A client's event stream ended: what it opened in its workspace is
    /// released, and it is forgotten.
    pub fn drop_client(&self, client: u64) {
        self.composites.drop_client(client);
        self.scratch.drop_client(client);
        self.explorers.drop_client(client);
        self.session_config.drop_client(client);
        if let Ok(Some(id)) = self.hub.workspace_of(client) {
            if let Some(s) = self.workspace(id) {
                s.drop_client(client);
            }
        }
        self.hub.forget(client);
    }

    /// The server is exiting: the registry is written down (with when each
    /// workspace was last worked in), and every workspace stops what it
    /// started.
    pub fn shutdown(&self) {
        self.save();
        let sessions: Vec<Arc<Workspace>> = std::mem::take(&mut *self.workspaces.lock().unwrap())
            .into_values()
            .collect();
        for s in sessions {
            s.shutdown();
        }
    }
}

/// A workspace asleep, as the dock lists it: no `status`, and `error`, why
/// it could not be started, when it could not.
fn asleep_entry(r: &Record, why: Option<&str>) -> Value {
    let name = Path::new(&r.root)
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_else(|| r.root.clone());
    json!({
        "id": r.id, "stable_id": r.meta.stable_id, "name": name, "label": r.meta.name, "root": r.root,
        "host": HostSpec::of(&r.meta.host),
        // On another machine: how the editor's `listWindows` names it
        // (`remote`), not connected while asleep.
        "remote": r.meta.host.remote_backend_info(false),
        "folder": r.meta.folder, "pinned": r.meta.pinned, "created": r.meta.created,
        "worked": r.meta.worked, "worktree": r.meta.worktree, "status": null, "error": why,
    })
}

/// Make a new git worktree of the repository `project` is in: on a new
/// branch `plan.branch` (default: `<repo>-N`, the first free) cut from
/// `plan.base` (default: the remote's default branch, else `HEAD`), in
/// `~/.local/share/fresh/workspace-server/worktrees/<repo>/<name>` on the host. Returns
/// the worktree's folder.
fn make_worktree(
    authority: &Authority,
    fs: &Fs,
    project: &Path,
    plan: &WorktreePlan,
) -> Result<(PathBuf, Worktree)> {
    let top = git(authority, &["rev-parse", "--show-toplevel"], project).map_err(|_| {
        err(
            Code::BadRequest,
            format!("{} is not in a git repository", project.display()),
        )
    })?;
    // The main repository, also when `project` is itself a worktree.
    let common = git(
        authority,
        &["rev-parse", "--path-format=absolute", "--git-common-dir"],
        project,
    )?;
    let repo = match common.strip_suffix("/.git") {
        Some(r) => r.to_string(),
        None => top,
    };
    let repo_name = Path::new(&repo)
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_else(|| "repo".into());
    let dir = root::data_dir(&PathBuf::from(fs.home_dir()?))
        .join("worktrees")
        .join(&repo_name);
    let exists = |p: &Path| fs.exists(root::host(p).as_host_path());
    let branch = match plan.branch {
        Some(b) => b.trim().to_string(),
        None => (1..)
            .map(|n| format!("{repo_name}-{n}"))
            .find(|n| {
                !exists(&dir.join(n))
                    && git(
                        authority,
                        &[
                            "rev-parse",
                            "--verify",
                            "--quiet",
                            &format!("refs/heads/{n}"),
                        ],
                        Path::new(&repo),
                    )
                    .is_err()
            })
            .unwrap_or_default(),
    };
    let base = match plan.base {
        Some(b) => b.to_string(),
        None => git(
            authority,
            &[
                "symbolic-ref",
                "--quiet",
                "--short",
                "refs/remotes/origin/HEAD",
            ],
            Path::new(&repo),
        )
        .unwrap_or_else(|_| "HEAD".into()),
    };
    let path = dir.join(&branch);
    if exists(&path) {
        fail!(Exists, "{} exists", path.display());
    }
    fs.create_dir_all(root::host(&dir).as_host_path())?;
    let target = path.to_string_lossy().into_owned();
    git(
        authority,
        &[
            "-C", &repo, "worktree", "add", &target, "-b", &branch, &base,
        ],
        Path::new(&repo),
    )?;
    let root = fs
        .canonicalize(root::host(&path).as_host_path())
        .map(PathBuf::from)?;
    Ok((root, Worktree { repo, branch }))
}

/// A container workspace's files are read here and its processes run in the
/// container, against the same paths: its root must be bind-mounted at its
/// own path there.
fn check_mounted(authority: &Authority, root: &Path) -> Result<()> {
    let seen = authority
        .run(
            "test",
            &["-d".into(), root.to_string_lossy().into()],
            Path::new("/"),
        )
        .map_err(|e| anyhow!("{}: cannot run docker: {e}", authority.name()))?;
    // `test` answers 0 or 1; anything else is docker's own failure.
    match seen.exit_code {
        0 => Ok(()),
        1 => fail!(
            BadRequest,
            "{}: {} is not a folder in the container; bind-mount it at the same path",
            authority.name(),
            root.display()
        ),
        _ => fail!(Failed, "{}: {}", authority.name(), seen.stderr.trim()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::workspace_server::host::error::code_of;
    use std::time::{Duration, Instant};
    use tokio::sync::mpsc::UnboundedReceiver;

    /// A workspace on another machine says so as the editor's
    /// `listWindows` does (`remote`); one here says nothing.
    #[test]
    fn a_remote_workspace_is_listed_as_the_editor_lists_it() {
        let ssh = HostSpec::Ssh {
            target: "deploy@build-01:2222".into(),
            identity: None,
            options: vec![],
        };
        let record = |host: &HostSpec| Record {
            id: 7,
            root: "/srv/app".into(),
            trusted: true,
            meta: Meta::new(host.spec(None).unwrap().unwrap()),
        };
        assert_eq!(
            asleep_entry(&record(&ssh), None)["remote"],
            json!({"kind": "ssh", "detail": "deploy@build-01", "connected": false})
        );
        assert_eq!(
            asleep_entry(&record(&HostSpec::Local), None)["remote"],
            Value::Null
        );
    }

    fn open(orch: &Orchestrator, root: &Path, trusted: bool) -> Arc<Workspace> {
        orch.open(&Open::new(HostSpec::Local, root.to_str().unwrap(), trusted))
            .unwrap()
            .0
    }

    /// A client viewing workspace `ws`, with its event stream open.
    fn client(
        orch: &Orchestrator,
        ws: u64,
    ) -> (
        u64,
        UnboundedReceiver<crate::workspace_server::host::hub::Message>,
    ) {
        let hello = orch.hello(&json!({ "workspace": ws }));
        let id = hello["client"].as_u64().unwrap();
        (id, orch.hub.take_stream(id).unwrap())
    }

    fn events(
        rx: &mut UnboundedReceiver<crate::workspace_server::host::hub::Message>,
    ) -> Vec<Value> {
        let mut out = Vec::new();
        while let Ok(m) = rx.try_recv() {
            out.push(Value::clone(&m));
        }
        out
    }

    fn until(mut f: impl FnMut() -> bool) -> bool {
        let end = Instant::now() + Duration::from_secs(10);
        while Instant::now() < end {
            if f() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(50));
        }
        false
    }

    #[test]
    fn ssh_config_hosts_are_its_aliases() {
        let home = tempfile::tempdir().unwrap();
        let ssh = home.path().join(".ssh");
        std::fs::create_dir_all(&ssh).unwrap();
        std::fs::write(
            ssh.join("config"),
            "# mine\nHost devbox build-*\n  HostName 10.0.0.5\n  User me\nHost *\n  ServerAliveInterval 30\n\
             Include extra.conf\nhost=gpu !nothere\nHost devbox\n",
        )
        .unwrap();
        std::fs::write(ssh.join("extra.conf"), "Host jump\n  Port 2222\n").unwrap();
        let fs = authority::Authority::local().fs();
        let names: Vec<String> = ssh_config_hosts(&fs, home.path())
            .into_iter()
            .map(|m| {
                assert!(m.ssh_config);
                assert_eq!(
                    m.host,
                    HostSpec::Ssh {
                        target: m.name.clone(),
                        identity: None,
                        options: Vec::new()
                    }
                );
                m.name
            })
            .collect();
        assert_eq!(names, ["devbox", "jump", "gpu"]);
        // No config: no hosts.
        let empty = tempfile::tempdir().unwrap();
        assert!(ssh_config_hosts(&fs, empty.path()).is_empty());
    }

    #[test]
    fn workspaces_are_isolated_from_each_other() {
        let (d1, d2) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        std::fs::write(d1.path().join("a.txt"), "one\n").unwrap();
        std::fs::write(d2.path().join("a.txt"), "two\n").unwrap();
        let orch = Orchestrator::new(false, None);
        let w1 = open(&orch, d1.path(), true);
        let w2 = open(&orch, d2.path(), true);
        assert_ne!(w1.id, w2.id);
        let ids: Vec<u64> = orch
            .list()
            .iter()
            .map(|e| e["id"].as_u64().unwrap())
            .collect();
        assert_eq!(ids, [w1.id, w2.id], "in the order opened");

        let (c1, mut rx1) = client(&orch, w1.id);
        let (c2, mut rx2) = client(&orch, w2.id);
        // The same relative path is each one's own file.
        let text = |c: u64| {
            let doc = orch
                .dispatch(c, "doc.open", &json!({"path": "a.txt"}))
                .unwrap()["doc"]
                .clone();
            orch.dispatch(c, "doc.text", &json!({"doc": doc, "start": 0, "end": 4}))
                .unwrap()["text"]
                .clone()
        };
        assert_eq!((text(c1), text(c2)), (json!("one\n"), json!("two\n")));

        // A terminal's output goes to its workspace's clients only.
        let t = orch
            .dispatch(c2, "term.open", &json!({"command": "echo hi from two"}))
            .unwrap()["term"]
            .clone();
        assert!(until(|| events(&mut rx2)
            .iter()
            .any(|e| e["ev"] == "term.exit" && e["term"] == t)));
        assert!(events(&mut rx1)
            .iter()
            .all(|e| !e["ev"].as_str().unwrap().starts_with("term.")));
        let attach = orch.dispatch(c1, "term.attach", &json!({ "term": t }));
        assert_eq!(code_of(&attach.unwrap_err()), Code::NotFound);

        // Status: each its own; every client hears every workspace's.
        let st = w1.status();
        assert_eq!(
            (st["docs"].clone(), st["viewers"].clone()),
            (json!(1), json!(1))
        );
        assert_eq!(w2.status()["terminals"][0]["state"], "exited");
        w2.publish_status();
        assert!(events(&mut rx1)
            .iter()
            .any(|e| e["ev"] == "workspace.status" && e["workspace"] == w2.id));
    }

    #[test]
    fn opening_an_open_folder_gives_its_workspace() {
        let d = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, d.path(), false);
        let (c, mut rx) = client(&orch, w.id);
        let again = orch
            .dispatch(
                c,
                "workspace.open",
                &json!({"root": d.path(), "host": {"kind": "local"}, "trusted": true}),
            )
            .unwrap();
        assert_eq!(again["workspace"]["id"], w.id);
        assert_eq!(again["workspace"]["status"]["trusted"], false, "as it was");
        assert_eq!(orch.list().len(), 1);
        assert!(events(&mut rx).iter().all(|e| e["ev"] != "workspace.added"));

        let missing = orch
            .dispatch(c, "workspace.open", &json!({"root": d.path().join("nope")}))
            .unwrap_err();
        assert_eq!(code_of(&missing), Code::NotFound);
        std::fs::write(d.path().join("f"), "").unwrap();
        let file = orch
            .dispatch(c, "workspace.open", &json!({"root": d.path().join("f")}))
            .unwrap_err();
        assert_eq!(code_of(&file), Code::BadRequest);
        let agent = orch
            .dispatch(
                c,
                "workspace.open",
                &json!({"root": d.path(), "agent": "sh"}),
            )
            .unwrap_err();
        assert_eq!(code_of(&agent), Code::Untrusted, "an agent needs trust");
    }

    #[test]
    fn windows_and_browsers_at_one_folder_share_its_workspace() {
        let (d, reg) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let orch = Orchestrator::new(false, store(reg.path()));
        let window = |orch: &Orchestrator| {
            orch.adopt(
                Arc::new(Authority::local()),
                d.path().join("."),
                None,
                Some(&Config::default()),
            )
        };
        let first = window(&orch);
        let second = window(&orch);
        assert_eq!(second.id, first.id, "a second window joins the first's");
        let browser = open(&orch, d.path(), true);
        assert_eq!(
            browser.id, first.id,
            "a browser opens the windows' workspace"
        );
        let (c, _rx) = client(&orch, first.id);
        let close = json!({"workspace": first.id});
        let held = orch.dispatch(c, "workspace.close", &close).unwrap_err();
        assert_eq!(code_of(&held), Code::Failed, "not closed under a window");

        orch.release(first.id);
        orch.release(first.id);
        assert!(
            orch.workspace(first.id).is_some(),
            "the registry keeps what a browser opened"
        );
        orch.dispatch(c, "workspace.close", &close).unwrap();

        let alone = window(&orch);
        orch.release(alone.id);
        assert!(
            orch.workspace(alone.id).is_none(),
            "a window's own workspace goes with its last window"
        );
    }

    #[test]
    fn closing_a_workspace_stops_it_and_tells_every_client() {
        let (d1, d2) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        std::fs::write(d1.path().join("a.txt"), "a\n").unwrap();
        let orch = Orchestrator::new(false, None);
        let w1 = open(&orch, d1.path(), true);
        let w2 = open(&orch, d2.path(), true);
        let (c1, mut rx1) = client(&orch, w1.id);
        let (c2, mut rx2) = client(&orch, w2.id);
        let doc = orch
            .dispatch(c1, "doc.open", &json!({"path": "a.txt"}))
            .unwrap()["doc"]
            .clone();
        orch.dispatch(
            c1,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": "x"}]}),
        )
        .unwrap();
        orch.dispatch(c1, "term.open", &json!({"command": "sleep 7303"}))
            .unwrap();

        let close = json!({ "workspace": w1.id });
        let e = orch.dispatch(c2, "workspace.close", &close).unwrap_err();
        assert_eq!(code_of(&e), Code::Unsaved);
        orch.dispatch(
            c2,
            "workspace.close",
            &json!({"workspace": w1.id, "discard": true}),
        )
        .unwrap();
        assert_eq!(
            w1.status()["terminals"],
            json!([]),
            "its terminals are closed"
        );
        for rx in [&mut rx1, &mut rx2] {
            assert!(events(rx)
                .iter()
                .any(|e| e["ev"] == "workspace.removed" && e["workspace"] == w1.id));
        }
        let gone = orch.dispatch(c1, "fs.list", &json!({})).unwrap_err();
        assert_eq!(code_of(&gone), Code::NotFound);
        assert_eq!(orch.list().len(), 1);

        // A client asking for a closed workspace views none: it has the
        // list, and the built-in skins.
        let hello = orch.hello(&json!({ "workspace": w1.id }));
        assert!(hello["workspace"].is_null());
        assert_eq!(hello["workspaces"].as_array().unwrap().len(), 1);
        let c = hello["client"].as_u64().unwrap();
        // (The built-in skins are the web client's, embedded with it.)
        #[cfg(feature = "web")]
        assert!(orch.dispatch(c, "skin.list", &json!({})).unwrap()["skins"]
            .as_array()
            .is_some_and(|s| !s.is_empty()));
        assert_eq!(
            code_of(&orch.dispatch(c, "fs.list", &json!({})).unwrap_err()),
            Code::NotFound
        );
        assert_eq!(
            code_of(&orch.dispatch(999, "fs.list", &json!({})).unwrap_err()),
            Code::UnknownClient
        );
    }

    #[test]
    fn an_agent_session_reports_its_state_and_asks_for_attention() {
        let d = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let (w, agent) = orch
            .open(&Open {
                agent: Some(
                    "echo working; sleep 1; printf 'Apply the change? [y/n] '; read a; echo got $a; printf '\\a'; sleep 30",
                ),
                ..Open::new(HostSpec::Local, d.path().to_str().unwrap(), true)
            })
            .unwrap();
        let agent = agent.unwrap();
        // Named after its command line, cut short.
        let name = "echo working; sleep 1; printf '…";
        let state = |w: &Workspace| {
            w.publish_status();
            let st = w.status();
            let t = st["terminals"][0].clone();
            assert_eq!(
                (t["id"].as_u64(), t["agent"].clone(), t["name"].clone()),
                (Some(agent), json!(true), json!(name))
            );
            (
                t["state"].as_str().unwrap().to_string(),
                st["attention"].clone(),
            )
        };
        assert!(until(|| state(&w).0 == "working"));
        assert!(until(|| state(&w).0 == "waiting"), "a question on screen");
        assert_eq!(state(&w).1, json!(format!("{name} is waiting for you")));
        w.seen();
        assert!(state(&w).1.is_null());
        // Answered: it works, then rings the bell.
        let (c, _rx) = client(&orch, w.id);
        orch.dispatch(c, "term.input", &json!({"term": agent, "data": "y\n"}))
            .unwrap();
        assert!(until(
            || state(&w).1 == json!(format!("{name} rang the bell"))
        ));
        orch.dispatch(c, "workspace.seen", &json!({})).unwrap();
        assert!(state(&w).1.is_null());
        orch.shutdown();
    }

    fn store(dir: &Path) -> Option<Registry> {
        Some(Registry::at(
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            dir.to_path_buf(),
        ))
    }

    #[test]
    fn a_plugin_sets_another_windows_state() {
        let (state, a_root, b_root) = (
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
        );
        let orch = Orchestrator::new(false, store(state.path()));
        let (a, b) = (
            open(&orch, a_root.path(), true),
            open(&orch, b_root.path(), true),
        );
        let (c, _rx) = client(&orch, a.id);
        orch.dispatch(
            c,
            "window_state.set",
            &json!({"plugin": "p", "key": "k", "value": 1, "workspace": b.id}),
        )
        .unwrap();
        // That window's, not the one viewed.
        let mine = orch.dispatch(c, "window_state.get", &json!({})).unwrap();
        assert_eq!(mine["state"], json!({}));
        let (d, _rx) = client(&orch, b.id);
        let theirs = orch.dispatch(d, "window_state.get", &json!({})).unwrap();
        assert_eq!(theirs["state"], json!({"p": {"k": 1}}));
        // One the server does not hold: refused.
        let gone = orch.dispatch(
            c,
            "window_state.set",
            &json!({"plugin": "p", "key": "k", "value": 1, "workspace": 999_999}),
        );
        assert!(gone.is_err());
        orch.shutdown();
    }

    #[test]
    fn declared_machines_are_listed_and_removed() {
        let (state, root) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let ssh = |target: &str| json!({"kind": "ssh", "target": target});
        // Declared in a server's file from before the registry, folded in.
        std::fs::create_dir_all(state.path().join("workspace-server")).unwrap();
        std::fs::write(
            state.path().join("workspace-server/orchestrator-7777.json"),
            json!({"machines": [
                {"name": "build", "host": ssh("build.invalid")},
                {"name": "gpu", "host": ssh("gpu.invalid")},
            ]})
            .to_string(),
        )
        .unwrap();
        // The declared ones (the server's own ~/.ssh/config hosts follow).
        let declared = |r: Value| -> Vec<String> {
            r["machines"]
                .as_array()
                .unwrap()
                .iter()
                .filter(|m| m["ssh_config"] == false)
                .map(|m| m["name"].as_str().unwrap().to_string())
                .collect()
        };
        {
            let orch = Orchestrator::new(false, store(state.path()));
            orch.restore().unwrap();
            let (c, _rx) = client(&orch, open(&orch, root.path(), true).id);
            let list = orch.dispatch(c, "machine.list", &json!({})).unwrap();
            assert_eq!(declared(list), ["build", "gpu"]);
            let left = orch
                .dispatch(c, "machine.remove", &json!({"name": "build"}))
                .unwrap();
            assert_eq!(declared(left), ["gpu"]);
            // One not declared: nothing changes.
            let left = orch
                .dispatch(c, "machine.remove", &json!({"name": "nope"}))
                .unwrap();
            assert_eq!(declared(left), ["gpu"]);
            orch.shutdown();
        }
        let orch = Orchestrator::new(false, store(state.path()));
        orch.restore().unwrap();
        let names: Vec<String> = orch.machines().into_iter().map(|m| m.name).collect();
        assert_eq!(names, ["gpu"], "the removal was kept");
        orch.shutdown();
    }

    #[test]
    fn the_registry_comes_back_after_a_restart() {
        let (state, d1, d2) = (
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
        );
        {
            let orch = Orchestrator::new(false, store(state.path()));
            let w1 = open(&orch, d1.path(), true).id;
            let w2 = open(&orch, d2.path(), false).id;
            let (c, mut rx) = client(&orch, w1);
            orch.dispatch(c, "folder.create", &json!({"path": "Features/Login"}))
                .unwrap();
            assert_eq!(orch.folders(), ["Features", "Features/Login"]);
            let set = json!({"workspace": w1, "name": "login fix", "folder": "Features/Login", "pinned": true});
            let e = orch.dispatch(c, "workspace.set", &set).unwrap()["workspace"].clone();
            assert_eq!(
                (e["label"].clone(), e["folder"].clone(), e["pinned"].clone()),
                (json!("login fix"), json!("Features/Login"), json!(true))
            );
            let evs = events(&mut rx);
            assert!(evs.iter().any(|e| e["ev"] == "orchestrator.folders"));
            assert!(evs
                .iter()
                .any(|e| e["ev"] == "workspace.changed" && e["workspace"]["id"] == w1));
            let nowhere = json!({"workspace": w1, "folder": "Nope"});
            assert_eq!(
                code_of(&orch.dispatch(c, "workspace.set", &nowhere).unwrap_err()),
                Code::NotFound
            );
            // A folder renamed carries its subfolders and workspaces.
            orch.dispatch(
                c,
                "folder.rename",
                &json!({"from": "Features", "to": "Work"}),
            )
            .unwrap();
            assert_eq!(orch.folders(), ["Work", "Work/Login"]);
            assert_eq!(orch.workspace(w1).unwrap().meta().folder, "Work/Login");
            let _ = w2;
            orch.shutdown();
        }
        // Every workspace comes back asleep, as it was kept, under ids of
        // this start.
        let orch = Orchestrator::new(false, store(state.path()));
        orch.restore().unwrap();
        assert_eq!(orch.folders(), ["Work", "Work/Login"]);
        let list = orch.list();
        assert_eq!(list.len(), 2);
        let at = |p: &Path| {
            list.iter()
                .find(|e| Path::new(e["root"].as_str().unwrap()) == p)
                .unwrap()
                .clone()
        };
        let (e1, e2) = (at(d1.path()), at(d2.path()));
        assert_eq!(
            (
                e1["label"].clone(),
                e1["folder"].clone(),
                e1["pinned"].clone()
            ),
            (json!("login fix"), json!("Work/Login"), json!(true))
        );
        assert!(e1["status"].is_null() && e1["error"].is_null(), "asleep");
        let (w1, w2) = (e1["id"].as_u64().unwrap(), e2["id"].as_u64().unwrap());
        let _ = (w1, w2);
        // Viewed, one starts as it was.
        let (c, _rx) = client(&orch, w1);
        assert_eq!(orch.workspace(w1).unwrap().status()["trusted"], true);
        // One that cannot be started stays asleep, with why, to retry.
        let d2_path = d2.path().to_path_buf();
        drop(d2);
        let retry = json!({ "workspace": w2 });
        assert!(orch.dispatch(c, "workspace.retry", &retry).is_err());
        let failed = orch.list().into_iter().find(|e| e["id"] == w2).unwrap();
        assert!(failed["error"].as_str().unwrap().contains("not a folder"));
        std::fs::create_dir_all(&d2_path).unwrap();
        let back = orch.dispatch(c, "workspace.retry", &retry).unwrap();
        assert_eq!(back["workspace"]["status"]["trusted"], false, "as it was");
        // A new workspace takes the next id; deleting a folder moves its
        // workspaces up.
        let d3 = tempfile::tempdir().unwrap();
        assert!(open(&orch, d3.path(), false).id > w2.max(w1));
        orch.dispatch(c, "folder.delete", &json!({"path": "Work"}))
            .unwrap();
        assert_eq!(orch.folders(), ["Login"]);
        assert_eq!(orch.workspace(w1).unwrap().meta().folder, "Login");
        // A workspace whose folder is gone by a start is gone from the
        // registry.
        orch.shutdown();
        std::fs::remove_dir_all(&d2_path).unwrap();
        let orch = Orchestrator::new(false, store(state.path()));
        orch.restore().unwrap();
        assert!(orch
            .list()
            .iter()
            .all(|e| Path::new(e["root"].as_str().unwrap()) != d2_path));
    }

    #[test]
    fn a_workspace_on_a_new_worktree_and_its_removal() {
        let tmp = tempfile::tempdir().unwrap();
        // A name of its own: the worktrees go under the host's home.
        let name = format!(
            "p{}",
            tmp.path()
                .file_name()
                .unwrap()
                .to_string_lossy()
                .trim_start_matches('.')
        );
        let repo = tmp.path().join(&name);
        std::fs::create_dir(&repo).unwrap();
        let git = |args: &[&str]| {
            let out = std::process::Command::new("git")
                .args(args)
                .current_dir(&repo)
                .output()
                .unwrap();
            assert!(
                out.status.success(),
                "{}",
                String::from_utf8_lossy(&out.stderr)
            );
        };
        git(&["init", "-q", "-b", "main"]);
        std::fs::write(repo.join("a.txt"), "a\n").unwrap();
        git(&["add", "."]);
        git(&[
            "-c",
            "user.name=t",
            "-c",
            "user.email=t@t",
            "commit",
            "-q",
            "-m",
            "a",
        ]);

        let orch = Orchestrator::new(false, None);
        let root = repo.to_str().unwrap();
        let plan = || {
            Some(WorktreePlan {
                branch: None,
                base: None,
            })
        };
        let restricted = Open {
            worktree: plan(),
            ..Open::new(HostSpec::Local, root, false)
        };
        assert_eq!(
            code_of(&orch.open(&restricted).err().unwrap()),
            Code::Untrusted
        );
        let (w, _) = orch
            .open(&Open {
                worktree: plan(),
                ..Open::new(HostSpec::Local, root, true)
            })
            .unwrap();
        let wt = w.meta().worktree.unwrap();
        assert_eq!(wt.branch, format!("{name}-1"));
        assert_eq!(Path::new(&wt.repo), repo.canonicalize().unwrap());
        let base = w.ws.root.parent().unwrap().to_path_buf();
        assert!(base.ends_with(format!(
            ".local/share/fresh/workspace-server/worktrees/{name}"
        )));
        assert!(w.ws.root.join("a.txt").exists());
        // The next one, from inside the first worktree: the same repository.
        let inside = w.ws.root.to_string_lossy().into_owned();
        let second = Open {
            worktree: Some(WorktreePlan {
                branch: Some("fix"),
                base: Some("main"),
            }),
            ..Open::new(HostSpec::Local, &inside, true)
        };
        let (w2, _) = orch.open(&second).unwrap();
        assert_eq!(w2.meta().worktree.unwrap().branch, "fix");
        assert_eq!(w2.meta().worktree.unwrap().repo, wt.repo);
        let again = Open {
            worktree: Some(WorktreePlan {
                branch: Some("fix"),
                base: None,
            }),
            ..Open::new(HostSpec::Local, root, true)
        };
        assert_eq!(code_of(&orch.open(&again).err().unwrap()), Code::Exists);

        // Closing with the worktree removes it; its branch stays.
        let dir = w.ws.root.clone();
        orch.close(w.id, false, true).unwrap();
        assert!(!dir.exists());
        git(&["rev-parse", "--verify", "--quiet", &format!("{name}-1")]);
        orch.close(w2.id, false, true).unwrap();
        let plain = open(&orch, &repo, true);
        assert_eq!(
            code_of(&orch.close(plain.id, false, true).unwrap_err()),
            Code::BadRequest,
            "not a worktree"
        );
        std::fs::remove_dir_all(base).unwrap();
    }

    #[test]
    fn running_agents_are_taken_up_again_after_a_restart() {
        let (state, d) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let root = d.path().to_str().unwrap();
        let id = {
            let orch = Orchestrator::new(false, store(state.path()));
            let (w, _) = orch
                .open(&Open {
                    agent: Some("sleep 7304"),
                    agent_resume: Some("echo resumed; sleep 7305"),
                    ..Open::new(HostSpec::Local, root, true)
                })
                .unwrap();
            // An agent that ended is not taken up again.
            w.open_terminal(
                msg::pty_size(80, 24, 0, 0),
                None,
                Some("true"),
                Some("echo never"),
            )
            .unwrap();
            assert!(until(|| w.status()["terminals"][1]["state"] == "exited"));
            orch.shutdown();
            w.id
        };
        let orch = Orchestrator::new(false, store(state.path()));
        orch.restore().unwrap();
        let w = orch.workspace(id).unwrap();
        let terms = w.status()["terminals"].clone();
        let commands: Vec<&str> = terms
            .as_array()
            .unwrap()
            .iter()
            .map(|t| t["command"].as_str().unwrap())
            .collect();
        assert_eq!(commands, ["echo resumed; sleep 7305"]);
        assert_eq!(terms[0]["resume"], "echo resumed; sleep 7305");
        orch.shutdown();
    }

    #[test]
    fn a_plugins_save_setting_is_written_as_the_editor_writes_it() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(&tmp.path().join("editor"));
        let orch = Orchestrator::new(false, None).with_directories(dirs.clone());
        let w = open(&orch, &root, false);
        let (a, mut rx) = client(&orch, w.id);
        let save = json!({"path": "editor.nerd_font_icons", "value": true});
        orch.dispatch(a, "config.save", &save).unwrap();
        assert!(events(&mut rx)
            .iter()
            .any(|e| e["ev"] == "settings.changed"));
        let config = orch.dispatch(a, "config.get", &json!({})).unwrap();
        assert_eq!(config["config"]["editor"]["nerd_font_icons"], true);
        // A path the configuration does not keep, or a value not of its
        // shape, is refused, as the editor refuses it.
        for bad in [
            json!({"path": "editor.no_such_setting", "value": true}),
            json!({"path": "editor.nerd_font_icons", "value": "yes"}),
        ] {
            let refused = orch.dispatch(a, "config.save", &bad).unwrap_err();
            assert_eq!(code_of(&refused), Code::BadRequest);
        }
        // The release notes the editor was built with, as it has them.
        let notes = orch.dispatch(a, "release.notes", &json!({})).unwrap();
        let typed: crate::workspace_server::protocol::msg::ReleaseNotes =
            serde_json::from_value(notes).unwrap();
        assert_eq!(
            typed.notes.map(|n| n.version),
            crate::release_notes::latest().map(|(v, _)| v.to_string())
        );
        orch.shutdown();
    }

    #[test]
    fn the_editors_manual_is_served_as_its_help_shows_it() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), false);
        let (a, _rx) = client(&orch, w.id);
        // The manual as the editor shows it, in the buffer it names.
        let manual = orch.dispatch(a, "help.manual", &json!({})).unwrap();
        let typed: crate::workspace_server::protocol::msg::HelpManual =
            serde_json::from_value(manual).unwrap();
        assert_eq!(typed.name, crate::app::help::HELP_MANUAL_BUFFER_NAME);
        let (text, styles) =
            crate::workspace_server::host::help::drawn(&crate::app::help::HELP_MANUAL_CONTENT);
        assert_eq!(typed.text, text);
        assert_eq!(typed.styles, styles);
        assert!(text.contains("Fresh"));
        orch.shutdown();
    }

    #[test]
    fn clients_share_the_editors_keymap_and_settings() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(&tmp.path().join("editor"));
        let orch = Orchestrator::new(false, None).with_directories(dirs.clone());
        let w = open(&orch, &root, false);
        let (a, mut rx) = client(&orch, w.id);

        let km = orch.dispatch(a, "keymap.get", &json!({})).unwrap();
        assert_eq!(km["keymap"], "default");
        let s = orch.dispatch(a, "settings.get", &json!({})).unwrap();
        assert_eq!(s["settings"]["keymap"], "default");

        let set = json!({"name": "keymap", "value": "emacs"});
        let s = orch.dispatch(a, "settings.set", &set).unwrap();
        assert_eq!(s["settings"]["keymap"], "emacs");
        assert!(events(&mut rx)
            .iter()
            .any(|e| e["ev"] == "settings.changed"));
        // In the user's config file, where the terminal editor reads it.
        let file = std::fs::read_to_string(dirs.config_path()).unwrap();
        assert!(file.contains("emacs"), "{file}");
        let km = orch.dispatch(a, "keymap.get", &json!({})).unwrap();
        assert_eq!(km["keymap"], "emacs");
        let typed: crate::workspace_server::protocol::msg::Keymap =
            serde_json::from_value(km).unwrap();
        assert!(typed
            .bindings
            .iter()
            .any(|b| b.keys == "C-x C-s" && b.action == "save"));

        let other = json!({"name": "lsp", "value": {}});
        let refused = orch.dispatch(a, "settings.set", &other).unwrap_err();
        assert_eq!(code_of(&refused), Code::BadRequest);
        orch.shutdown();
    }

    /// A client's plugins read the configuration as the editor's plugins
    /// read theirs (`getConfig`, `getPluginConfig`): the defaults of the
    /// fields they declared and the settings they set for the session over
    /// the user's file, the client's own; a setting saved to the file is the
    /// file's from then on.
    #[test]
    fn a_clients_plugins_read_the_config_with_their_session_over_it() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(&tmp.path().join("editor"));
        let orch = Orchestrator::new(false, None).with_directories(dirs);
        let w = open(&orch, &root, false);
        let (a, _rx) = client(&orch, w.id);
        let (b, _rx_b) = client(&orch, w.id);
        let shown = |config: &Value| {
            config["config"]["plugins"]["welcome_screen"]["settings"]["show_on_startup"].clone()
        };
        let get = |c: u64| orch.dispatch(c, "config.get", &json!({})).unwrap();

        let declared = orch
            .dispatch(
                a,
                "config.declare",
                &json!({"plugin": "welcome_screen", "method": "defineConfigBoolean", "field": "show_on_startup", "options": {"default": true}}),
            )
            .unwrap();
        assert_eq!(shown(&declared), json!(true));
        let path = "plugins.welcome_screen.settings.show_on_startup";
        let set = orch
            .dispatch(a, "config.set", &json!({"path": path, "value": false}))
            .unwrap();
        assert_eq!(shown(&set), json!(false));
        assert_eq!(shown(&get(a)), json!(false));
        // Another client's session is its own.
        assert_eq!(shown(&get(b)), Value::Null);
        // Refused as the editor refuses it: no config of that shape.
        let refused = orch.dispatch(
            a,
            "config.set",
            &json!({"path": "editor.tab_size", "value": "wide"}),
        );
        assert_eq!(code_of(&refused.unwrap_err()), Code::BadRequest);

        // Saved to the user's file: the file's value from now on.
        orch.dispatch(a, "config.save", &json!({"path": path, "value": true}))
            .unwrap();
        assert_eq!(shown(&get(a)), json!(true));
        assert_eq!(shown(&get(b)), json!(true));
        orch.shutdown();
    }

    #[test]
    fn a_clients_baselines_diff_the_file_at_head_against_disk() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let file = root.join("a.txt");
        std::fs::write(&file, "one\ntwo\nthree\n").unwrap();
        let git = |args: &[&str]| {
            let ok = std::process::Command::new("git")
                .args(["-c", "user.name=t", "-c", "user.email=t@example.invalid"])
                .args(["-c", "commit.gpgsign=false"])
                .args(args)
                .current_dir(&root)
                .output()
                .unwrap()
                .status
                .success();
            assert!(ok, "git {args:?}");
        };
        git(&["init", "-q"]);
        git(&["add", "-A"]);
        git(&["commit", "-q", "-m", "first"]);
        std::fs::write(&file, "one\nTWO\nthree\nfour\n").unwrap();

        let orch = Orchestrator::new(false, None);
        let w = open(&orch, &root, true);
        let (a, _rx) = client(&orch, w.id);
        let path = file.to_string_lossy().into_owned();
        let register = |kind: &str, git_ref: Value| {
            let r = orch
                .dispatch(
                    a,
                    "baseline.register",
                    &json!({"path": path, "kind": kind, "git_ref": git_ref}),
                )
                .unwrap();
            r["baseline"].as_u64().unwrap()
        };
        let head = register("gitRef", json!("HEAD"));
        let disk = register("disk", Value::Null);
        let pair = orch
            .dispatch(a, "baseline.pair", &json!({"old": head, "new": disk}))
            .unwrap();
        let typed: fresh_core::api::DiffBaselineResult = serde_json::from_value(pair).unwrap();
        // "two" became "TWO" (line 1), and "four" was added (line 3).
        let new_lines: Vec<u32> = typed
            .hunks
            .iter()
            .flat_map(|h| h.new_start..h.new_start + h.new_count)
            .collect();
        assert_eq!(new_lines, vec![1, 3], "{:?}", typed.hunks);

        // Refreshed after the file changes back, the two are the same.
        std::fs::write(&file, "one\ntwo\nthree\n").unwrap();
        orch.dispatch(a, "baseline.refresh", &json!({"baseline": disk}))
            .unwrap();
        let pair = orch
            .dispatch(a, "baseline.pair", &json!({"old": head, "new": disk}))
            .unwrap();
        assert_eq!(pair["hunks"], json!([]));

        // Another client does not see them; released, they are gone.
        let (b, _rx_b) = client(&orch, w.id);
        let other = orch.dispatch(b, "baseline.pair", &json!({"old": head, "new": disk}));
        assert_eq!(code_of(&other.unwrap_err()), Code::NotFound);
        orch.dispatch(a, "baseline.release", &json!({"baseline": disk}))
            .unwrap();
        let gone = orch.dispatch(a, "baseline.pair", &json!({"old": head, "new": disk}));
        assert_eq!(code_of(&gone.unwrap_err()), Code::NotFound);
        orch.shutdown();
    }

    #[test]
    fn keys_are_read_as_the_editor_reads_a_bindings_keys() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let r = orch
            .dispatch(
                a,
                "keys.parse",
                &json!({"keys": ["Return", "Escape", "C-x C-s", "q", "S-Tab", "nonsense-key"]}),
            )
            .unwrap();
        let keys = &r["keys"];
        assert_eq!(keys[0], "enter");
        assert_eq!(keys[1], "escape");
        assert_eq!(keys[2], "C-x C-s");
        assert_eq!(keys[3], "q");
        assert!(keys[4].is_string(), "{keys}");
        assert_eq!(keys[5], Value::Null);
        // A single key's label is the editor's for a mode's binding; a
        // chord has none.
        let labels = &r["labels"];
        assert_eq!(
            labels[3],
            json!(crate::input::keybindings::format_keybinding(
                &crossterm::event::KeyCode::Char('q'),
                &crossterm::event::KeyModifiers::NONE
            ))
        );
        assert_eq!(labels[2], Value::Null);
        assert_eq!(labels[5], Value::Null);
        orch.shutdown();
    }

    #[test]
    fn the_keymap_carries_the_labels_the_editor_gives_its_plugins() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let r = orch.dispatch(a, "keymap.get", &json!({})).unwrap();
        let config = crate::config::Config::default();
        let resolver = crate::input::keybindings::KeybindingResolver::new(&config);
        let (action, context, label) = resolver
            .action_labels()
            .into_iter()
            .find(|(a, c, _)| a == "save" && c == "normal")
            .expect("the default keymap binds save");
        assert_eq!(
            r["labels"][&action][&context],
            json!(label),
            "{}",
            r["labels"]
        );
        orch.shutdown();
    }

    #[test]
    fn the_whole_configuration_is_the_editors() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let r = orch.dispatch(a, "config.get", &json!({})).unwrap();
        // Settings no client has an equivalent of are there too.
        assert!(r["config"]["editor"]["search"].is_object(), "{r}");
        assert!(r["config"]["active_keybinding_map"].is_string(), "{r}");
        orch.shutdown();
    }

    #[test]
    fn a_buffers_indentation_is_the_editors() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(
            tmp.path().join(".editorconfig"),
            "root = true\n[*.c]\nindent_style = tab\nindent_size = 8\n",
        )
        .unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        // The editor's own words, as `t!` finds them.
        let r = orch
            .dispatch(a, "i18n.strings", &json!({"prefix": "lsp."}))
            .unwrap();
        let strings = r["strings"].as_object().unwrap();
        assert!(strings.contains_key("lsp.no_references"), "{r}");
        assert!(strings.keys().all(|k| k.starts_with("lsp.")), "{r}");
        // A file the project's .editorconfig names: its indentation.
        let c = tmp.path().join("x.c").to_string_lossy().into_owned();
        let r = orch
            .dispatch(
                a,
                "config.indentation",
                &json!({"path": c, "language": "c"}),
            )
            .unwrap();
        assert_eq!(r, json!({"tab_size": 8, "use_tabs": true}));
        // No file: the configuration's.
        let config = orch.dispatch(a, "config.get", &json!({})).unwrap();
        let editor = &config["config"]["editor"];
        let r = orch.dispatch(a, "config.indentation", &json!({})).unwrap();
        assert_eq!(
            r,
            json!({"tab_size": editor["tab_size"], "use_tabs": editor["use_tabs"]})
        );
        orch.shutdown();
    }

    #[test]
    fn two_documents_are_compared_as_the_editor_compares_buffers() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("a.txt"), "one\ntwo\nthree\n").unwrap();
        std::fs::write(tmp.path().join("b.txt"), "one\nTWO\nthree\nfour\n").unwrap();
        std::fs::write(tmp.path().join("c.bin"), b"\x00\x01\x02binary").unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let doc = |path: &str| {
            orch.dispatch(a, "doc.open", &json!({ "path": path }))
                .unwrap()["doc"]
                .clone()
        };
        let (left, right) = (doc("a.txt"), doc("b.txt"));
        orch.dispatch(
            a,
            "doc.edit",
            &json!({"doc": right, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": "zero\n"}]}),
        )
        .unwrap();
        let got = orch
            .dispatch(a, "doc.compare", &json!({"left": left, "right": right}))
            .unwrap();
        // The live text, edits included, read at the documents' versions.
        let want =
            fresh_core::diff::compare(b"one\ntwo\nthree\n", b"zero\none\nTWO\nthree\nfour\n", 0, 1);
        assert_eq!(got, serde_json::to_value(&want).unwrap());
        assert_eq!(got["rightVersion"], 1);
        assert!(!want.hunks.is_empty());

        let binary = orch.dispatch(
            a,
            "doc.compare",
            &json!({"left": left, "right": doc("c.bin")}),
        );
        let e = binary.unwrap_err();
        assert_eq!(code_of(&e), Code::BadRequest);
        assert!(e.to_string().contains("is a binary file"), "{e}");
        orch.shutdown();
    }

    #[test]
    fn a_document_says_where_it_differs_from_its_saved_text() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("a.txt"), "one\ntwo\nthree\n").unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let doc = orch
            .dispatch(a, "doc.open", &json!({"path": "a.txt"}))
            .unwrap()["doc"]
            .clone();
        let unsaved = || {
            orch.dispatch(a, "doc.unsaved", &json!({"doc": doc}))
                .unwrap()
        };
        assert_eq!(unsaved()["ranges"], json!([]));
        orch.dispatch(
            a,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 4, "text": "TWO "}]}),
        )
        .unwrap();
        let after: crate::workspace_server::protocol::msg::Unsaved =
            serde_json::from_value(unsaved()).unwrap();
        assert_eq!(after.version, 1);
        // The ranges cover the inserted text, on the second line.
        assert!(!after.ranges.is_empty());
        assert!(
            after
                .ranges
                .iter()
                .all(|[s, e]| *s >= 4 && *e <= 12 && s < e),
            "{:?}",
            after.ranges
        );
        orch.dispatch(a, "doc.save", &json!({"doc": doc})).unwrap();
        assert_eq!(unsaved()["ranges"], json!([]));
        orch.shutdown();
    }

    #[test]
    fn a_virtual_buffers_language_is_the_file_its_name_stands_for() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(false, None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, w.id);
        let of = |name: &str| {
            orch.dispatch(a, "language.of_name", &json!({ "name": name }))
                .unwrap()
        };
        // A file at a commit (git_log, git_blame): the file's language.
        let at_commit = of("*abc1234:src/main.rs*");
        assert_eq!(at_commit["language"], "rust");
        let file = crate::workspace_server::host::languages::of_path(
            std::path::Path::new("src/main.rs"),
            None,
        )
        .unwrap();
        assert!(file.syntax.is_some());
        assert_eq!(at_commit["syntax"], json!(file.syntax));
        assert_eq!(of("*OLD:web/app.ts*")["language"], "typescript");
        // A panel's name stands for no file.
        assert_eq!(of("*Git Log*"), json!({"language": null, "syntax": null}));
        orch.shutdown();
    }

    #[test]
    fn a_files_view_state_is_kept_as_the_editor_keeps_it_and_its_folds_follow_their_lines() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let text = "fn a() {\n    x\n}\n\nfn b() {\n    y\n}\n";
        std::fs::write(root.join("a.rs"), text).unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(&tmp.path().join("editor"));
        let orch = Orchestrator::new(false, None).with_directories(dirs.clone());
        let w = open(&orch, &root, true);
        let (a, _rx) = client(&orch, w.id);
        let doc = orch
            .dispatch(a, "doc.open", &json!({"path": "a.rs"}))
            .unwrap()["doc"]
            .clone();
        let get = || {
            orch.dispatch(a, "view_state.get", &json!({"doc": doc}))
                .unwrap()["state"]
                .clone()
        };
        assert!(get().is_null());
        let state = json!({
            "cursor": {"position": 27, "anchor": 25},
            "additional_cursors": [{"position": 9}],
            "scroll": {"top_byte": 18, "left_column": 2},
            "folds": [{"header_line": 4, "end_line": 5}],
        });
        orch.dispatch(a, "view_state.set", &json!({"doc": doc, "state": state}))
            .unwrap();
        // In the editor's own per-file store, where the terminal editor
        // reads it when it opens the file; the fold's header text taken
        // from the document.
        let kept = crate::workspace::PersistedFileWorkspace::load_in(
            &dirs.data_dir,
            &root.join("a.rs"),
            &[],
        )
        .expect("kept in file_states");
        assert_eq!(kept.cursor.position, 27);
        assert_eq!(kept.folds[0].header_text.as_deref(), Some("fn b() {"));
        let got = get();
        assert_eq!(got["cursor"]["position"], 27);
        assert_eq!(got["cursor"]["anchor"], 25);
        assert_eq!(got["additional_cursors"][0]["position"], 9);
        assert_eq!(got["scroll"]["top_byte"], 18);
        assert_eq!(got["scroll"]["left_column"], 2);
        assert_eq!(got["folds"][0]["header_line"], 4);
        assert_eq!(got["folds"][0]["end_line"], 5);

        // Two lines added above: the fold is found on the line its header
        // is now on, its end moved as much.
        orch.dispatch(
            a,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": "// a\n// b\n"}]}),
        )
        .unwrap();
        let got = get();
        assert_eq!(got["folds"][0]["header_line"], 6);
        assert_eq!(got["folds"][0]["end_line"], 7);
        // The header's text gone: the fold is dropped, not put on other text.
        let at = "// a\n// b\nfn a() {\n    x\n}\n\n".len();
        orch.dispatch(
            a,
            "doc.edit",
            &json!({"doc": doc, "base": 1, "ops": [{"t": "del", "pos": at, "len": "fn b() {".len()}, {"t": "ins", "pos": at, "text": "struct S {"}]}),
        )
        .unwrap();
        // No folds kept: the editor leaves the field out.
        assert_eq!(get().get("folds"), None);

        // Positions past the end are brought within the text.
        let state = json!({"cursor": {"position": 10_000}, "scroll": {"top_byte": 10_000}});
        orch.dispatch(a, "view_state.set", &json!({"doc": doc, "state": state}))
            .unwrap();
        let len = text.len() + "// a\n// b\n".len() + "struct S {".len() - "fn b() {".len();
        assert_eq!(get()["cursor"]["position"], len);
        assert_eq!(get()["scroll"]["top_byte"], len);

        // An untitled document's is its own, kept while it is (and by its
        // recovery entry: `recovery.rs`), brought within its text.
        let untitled = orch.dispatch(a, "doc.new", &json!({})).unwrap()["doc"].clone();
        let none = orch
            .dispatch(a, "view_state.get", &json!({"doc": untitled}))
            .unwrap();
        assert!(none["state"].is_null());
        orch.dispatch(
            a,
            "doc.edit",
            &json!({"doc": untitled, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": "one\ntwo\n"}]}),
        )
        .unwrap();
        orch.dispatch(
            a,
            "view_state.set",
            &json!({"doc": untitled, "state": {"cursor": {"position": 6, "anchor": 4}, "scroll": {"top_byte": 400}}}),
        )
        .unwrap();
        let got = orch
            .dispatch(a, "view_state.get", &json!({"doc": untitled}))
            .unwrap()["state"]
            .clone();
        assert_eq!(got["cursor"]["position"], 6);
        assert_eq!(got["cursor"]["anchor"], 4);
        assert_eq!(got["scroll"]["top_byte"], "one\ntwo\n".len());
        orch.shutdown();
    }

    #[cfg(feature = "plugins")]
    #[test]
    fn clients_get_the_editors_plugins_compiled_with_their_strings() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(&tmp.path().join("editor"));
        let own = dirs.config_dir.join("plugins");
        std::fs::create_dir_all(&own).unwrap();
        std::fs::write(
            own.join("hello.ts"),
            "const editor = getEditor();\nconst n: number = 1;\neditor.setStatus(editor.t(\"hi\", { n: String(n) }));\n",
        )
        .unwrap();
        std::fs::write(
            own.join("hello.i18n.json"),
            r#"{"en": {"hi": "Hello %{n}"}, "xx": {"hi": "Other"}}"#,
        )
        .unwrap();
        std::fs::write(own.join("off.ts"), "getEditor();\n").unwrap();
        std::fs::write(
            dirs.config_path(),
            r#"{"plugins": {"off": {"enabled": false}}}"#,
        )
        .unwrap();
        let dirs_data = dirs.data_dir.clone();
        let orch = Orchestrator::new(false, None).with_directories(dirs);
        let w = open(&orch, &root, false);
        let (a, _rx) = client(&orch, w.id);

        let listed = orch.dispatch(a, "plugins.list", &json!({})).unwrap();
        let typed: crate::workspace_server::protocol::msg::Plugins =
            serde_json::from_value(listed).unwrap();
        let hello = typed.plugins.iter().find(|p| p.name == "hello").unwrap();
        // Compiled: the type annotation is gone.
        assert!(hello.js.contains("editor.setStatus"), "{}", hello.js);
        assert!(!hello.js.contains(": number"), "{}", hello.js);
        assert_eq!(hello.strings["hi"], "Hello %{n}");
        assert!(typed.plugins.iter().all(|p| p.name != "off"));
        // The editor's data folder, for `editor.getDataDir()`.
        assert_eq!(typed.data_dir, dirs_data.to_string_lossy());
        orch.shutdown();
    }
}
