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
//! were running starts at once, to take them up. One an editor window took
//! up goes back to sleep when its last window goes, unless a connected
//! client works in it (a request of the client named it) or it was opened
//! (`workspace.open`) or started for its agents. A workspace that cannot
//! be started (its host unreachable, its folder gone) stays listed with
//! why, to retry or dismiss.

use crate::config::Config;
use crate::services::authority::{AuthorityPayload, Machine, SessionAuthoritySpec};
use crate::workspace_server::host::authority::{self, Authority, HostSpec};
use crate::workspace_server::host::detection::Detection;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::hub::Hub;
use crate::workspace_server::host::registry::{self, PersistedWindow, Registry};
pub use crate::workspace_server::host::registry::{Kept, Worktree};
use crate::workspace_server::host::root::{self, Fs, Root};
use crate::workspace_server::host::terminal;
use crate::workspace_server::host::workspace::{args, Workspace};
use crate::workspace_server::protocol::msg::{self, Request as _};
use anyhow::{anyhow, Result};
use fresh_core::WindowId;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::{BTreeMap, HashMap, HashSet};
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
    /// Its identity: the editor window's, the registry's, the one
    /// requests name it by (`workspace`).
    pub stable_id: WindowId,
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
            stable_id: WindowId::generate(),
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
    /// Where it is listed (the order the server listed it in).
    pub seq: u64,
    pub root: String,
    pub trusted: bool,
    pub meta: Meta,
}

impl Record {
    /// The workspace the registry found as `e`, listed `seq`th; none for a
    /// file that predates durable ids (its window gives it one when it next
    /// saves it).
    fn found(seq: u64, e: PersistedWindow) -> Option<Record> {
        if !e.durable {
            return None;
        }
        let k = e.kept;
        Some(Record {
            seq,
            root: e.root.to_string_lossy().into_owned(),
            trusted: k.trusted,
            meta: Meta {
                stable_id: e.id,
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
            tracing::warn!("workspace {}: {e:#}", self.meta.stable_id);
        }
    }

    /// Write its state (agents running, when worked in) into its file in
    /// `registry`; its folder, name and host are written when they change.
    fn keep_state(&self, registry: &Registry) {
        let written =
            registry.write_kept(Path::new(&self.root), &self.meta.stable_id, &self.kept());
        if let Err(e) = written {
            tracing::warn!("workspace {}: {e:#}", self.meta.stable_id);
        }
    }
}

/// Who takes up a workspace kept asleep in the registry.
enum Waker<'a> {
    /// The registry's own reasons (boot, the dock, a client's
    /// `workspace.open`): on the authority given, else reached as the
    /// registry keeps the host, with the trust the registry kept and the
    /// folder's configuration.
    Registry(Option<Arc<Authority>>),
    /// An editor window, bringing its authority and its configuration (none:
    /// the folder's). The window's trust decides, not the kept one.
    Window(Arc<Authority>, Option<&'a Config>),
}

/// The dock's own file beside the registry: its folders.
#[derive(Default, Serialize, Deserialize)]
struct Dock {
    #[serde(default)]
    folders: Vec<String>,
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
                seq: 0,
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
    /// The started workspaces, by `stable_id`: each request names the one
    /// it is about (`workspace`).
    workspaces: Mutex<BTreeMap<WindowId, Arc<Workspace>>>,
    /// Workspaces kept that are not started: asleep, or, with why, ones
    /// that could not be started.
    asleep: Mutex<BTreeMap<WindowId, (Record, Option<String>)>>,
    /// The dock's folders, in order.
    folders: Mutex<Vec<String>>,
    next: AtomicU64,
    /// Where its workspaces are kept; none: nothing is kept.
    store: Option<Registry>,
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
    adopted: Mutex<HashSet<WindowId>>,
    /// How many editor windows are clients of each workspace
    /// ([`Self::adopt`]); a workspace they hold is not closed under them.
    windows: Mutex<BTreeMap<WindowId, usize>>,
    /// Held while a workspace is found or made for a folder, so two asking
    /// for one folder at once get one workspace.
    joining: Mutex<()>,
    /// The whole registry has been read ([`Self::load`]): until something
    /// lists every workspace, only the folders asked for are read.
    loaded: std::sync::atomic::AtomicBool,
    /// The workspaces kept started whoever works in them: opened from the
    /// dock (`workspace.open`), or started to take their agents up. They,
    /// and those a connected client works in (its requests named them,
    /// [`Hub::join`]), stay started when the last editor window on them
    /// goes ([`Self::is_held`]); others a window started go back to sleep
    /// with it.
    held: Mutex<HashSet<WindowId>>,
    /// The last terminal id each workspace gave, kept past the workspace:
    /// one started again under the same id goes on from it, so a terminal of
    /// the one before is never named by an id a new one has. A request
    /// about one of those (an editor closing the handle it held) then finds
    /// no terminal, instead of closing the new one.
    term_ids: Mutex<HashMap<WindowId, terminal::TermIds>>,
    /// The composite buffers laid out for clients that run the editor's
    /// plugins (`composite.*`).
    composites: crate::workspace_server::host::composites::Composites,
    /// The plugins' staging directories (`scratch.*`).
    scratch: crate::workspace_server::host::scratch::Scratch,
    /// Each client's file-explorer decorations and slot overrides, in each
    /// workspace.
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
    /// The id a new workspace takes (`window.mint`'s, for the window
    /// prepared for it); none: a new one.
    pub id: Option<&'a WindowId>,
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
            id: None,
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
    pub fn new(store: Option<Registry>) -> Self {
        Orchestrator {
            hub: Arc::default(),
            workspaces: Mutex::default(),
            asleep: Mutex::default(),
            folders: Mutex::default(),
            next: AtomicU64::new(0),
            store,
            dirs: None,
            detection: Arc::default(),
            host_env: authority::HostEnv::default(),
            adopted: Mutex::default(),
            windows: Mutex::default(),
            joining: Mutex::default(),
            loaded: std::sync::atomic::AtomicBool::new(false),
            held: Mutex::default(),
            term_ids: Mutex::default(),
            composites: Default::default(),
            scratch: Default::default(),
            explorers: Default::default(),
            session_config: Default::default(),
        }
    }

    /// The editor's configuration is kept in `dirs` (not the system's
    /// directories): for tests.
    pub fn with_directories(mut self, dirs: crate::config_io::DirectoryContext) -> Self {
        self.dirs = Some(dirs);
        self
    }

    /// The terminal ids of workspace `id` ([`Self::term_ids`]).
    fn term_ids(&self, id: &WindowId) -> terminal::TermIds {
        self.term_ids
            .lock()
            .unwrap()
            .entry(id.clone())
            .or_default()
            .clone()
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

    /// The configuration of a workspace at `root`, read now
    /// ([`languages::config_at`]), else the defaults. Read each time, so a
    /// setting saved (by any client, or in the file) is the next read's.
    ///
    /// [`languages::config_at`]: crate::workspace_server::host::languages::config_at
    fn config_for(&self, root: &Path) -> Arc<Config> {
        Arc::new(
            self.directories()
                .map(|dirs| crate::workspace_server::host::languages::config_at(&dirs, root))
                .unwrap_or_default(),
        )
    }

    /// The configuration a workspace at `root` starts with: the window's
    /// (`window`) when an editor window takes it up, whether the workspace
    /// is new or kept asleep in the registry, else the editor's for the
    /// folder. The window's can differ from the folder's (a `--config` file,
    /// settings it was started with), and its workspace runs what it runs.
    fn starting_config(&self, window: Option<&Config>, root: &Path) -> Arc<Config> {
        match window {
            Some(c) => {
                // The window's own configuration already carries the
                // installed packages' languages when an editor built it,
                // but not when it is the one a daemon read from the files
                // before its editor existed (#4002).
                let mut config = c.clone();
                if let Some(dirs) = self.directories() {
                    crate::workspace_server::host::languages::with_installed_packages(
                        &dirs,
                        &mut config,
                    );
                }
                crate::workspace_server::host::languages::configure(&config);
                Arc::new(config)
            }
            None => self.config_for(root),
        }
    }

    /// The folder whose configuration request `m` of client `client`
    /// reads: the root of the workspace it names (the project's layer is
    /// that folder's), or the server's own folder when it names none.
    fn config_root(&self, client: u64, m: &Value) -> Result<PathBuf> {
        Ok(match named_in(m)? {
            Some(_) => self.named(client, m)?.ws.root.clone(),
            None => std::env::current_dir().unwrap_or_default(),
        })
    }

    /// The configuration client `client` reads: the editor's for its
    /// workspace's folder `root`, with the client's session over it
    /// ([`crate::workspace_server::host::session_config`]).
    fn client_config(&self, client: u64, root: &Path) -> Config {
        self.session_config.resolve(client, &self.config_for(root))
    }

    /// The configuration request `m` of client `client` reads, for the
    /// folder it names ([`Self::config_root`]).
    fn config_of(&self, client: u64, m: &Value) -> Result<Config> {
        Ok(self.client_config(client, &self.config_root(client, m)?))
    }

    /// The settings UI's view of client `client`'s configuration, for the
    /// folder request `m` names, for `f`.
    fn with_settings_ui<R>(
        &self,
        client: u64,
        m: &Value,
        f: impl FnOnce(&crate::workspace_server::host::settings_ui::Workspace) -> Result<R>,
    ) -> Result<R> {
        let Some(dirs) = self.directories() else {
            fail!(Failed, "the editor's config folder cannot be found");
        };
        let root = self.config_root(client, m)?;
        let config = self.client_config(client, &root);
        let plugins = self.session_config.schemas(client);
        let tokens = self.session_config.tokens(client);
        // The web client's skins (`web.skin`'s choices): the user's own
        // from the named workspace's host, else the built-in ones.
        let session = self.named_if_any(client, m)?;
        let skins = crate::workspace_server::host::skins::options(session.as_ref().map(|s| &*s.ws));
        f(&crate::workspace_server::host::settings_ui::Workspace {
            dirs: &dirs,
            root: &root,
            config: &config,
            plugins: &plugins,
            tokens: &tokens,
            skins: &skins,
        })
    }

    /// Request `op` of client `client` that [`Self::dispatch`] does not
    /// carry out itself: the editor's keymap and settings (see
    /// [`crate::workspace_server::host::settings`]) as its configuration for
    /// the workspace the request names has them, and `config.*`, that
    /// configuration; any other operation, the workspace it names.
    fn dispatch_settings(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        use crate::workspace_server::host::settings;
        use crate::workspace_server::host::settings_ui;
        self.known(client)?;
        let resolved = |config: Config| -> Result<Value> {
            Ok(serde_json::to_value(msg::ResolvedConfig {
                config: serde_json::to_value(&config)?,
            })?)
        };
        Ok(match op {
            msg::KeymapGet::OP => {
                let _: msg::KeymapGet = args(op, m)?;
                serde_json::to_value(settings::keymap(&self.config_of(client, m)?))?
            }
            msg::SettingsGet::OP => {
                let _: msg::SettingsGet = args(op, m)?;
                serde_json::to_value(settings::settings(&self.config_of(client, m)?)?)?
            }
            msg::ConfigGet::OP => {
                let _: msg::ConfigGet = args(op, m)?;
                resolved(self.config_of(client, m)?)?
            }
            // A plugin's `setSetting`, for the client's session, as the
            // editor's `handle_set_setting` checks and keeps it.
            msg::ConfigSet::OP => {
                let r: msg::ConfigSet = args(op, m)?;
                let now = self.config_of(client, m)?;
                self.session_config.set(client, &now, &r.path, r.value)?;
                resolved(self.config_of(client, m)?)?
            }
            // A plugin's settings field declared (`defineConfigX`): its
            // default, for the client's session, as the editor's
            // `handle_add_plugin_config_field` lays it.
            msg::ConfigDeclare::OP => {
                let r: msg::ConfigDeclare = args(op, m)?;
                self.session_config
                    .declare(client, r.plugin, &r.method, &r.field, &r.options, &r.order)?;
                resolved(self.config_of(client, m)?)?
            }
            msg::StatusRegister::OP => {
                let r: msg::StatusRegister = args(op, m)?;
                self.session_config
                    .register_token(client, &r.plugin, &r.token, &r.title)?;
                serde_json::to_value(msg::Empty {})?
            }
            msg::ConfigIndentation::OP => {
                let r: msg::ConfigIndentation = args(op, m)?;
                // The editor's own resolution for a buffer it opens: a
                // file's `.editorconfig` (read through the workspace's
                // filesystem), then the language's and global settings.
                let mut buffer = crate::state::BufferSettings::default();
                if let (Some(path), Some(_)) = (&r.path, named_in(m)?) {
                    let s = self.named(client, m)?;
                    buffer.editorconfig = crate::services::editorconfig::resolve_for_file(
                        &*s.ws.fs(),
                        Path::new(path),
                    );
                }
                buffer.apply_config(&crate::config::BufferConfig::resolve(
                    &self.config_of(client, m)?,
                    r.language.as_deref(),
                ));
                serde_json::to_value(msg::Indentation {
                    tab_size: buffer.tab_size,
                    use_tabs: buffer.use_tabs,
                })?
            }
            msg::SettingsPagesGet::OP => {
                let r: msg::SettingsPagesGet = args(op, m)?;
                serde_json::to_value(self.with_settings_ui(client, m, |w| settings_ui::get(w, r))?)?
            }
            msg::SettingsEntryGet::OP => {
                let r: msg::SettingsEntryGet = args(op, m)?;
                serde_json::to_value(
                    self.with_settings_ui(client, m, |w| settings_ui::entry(w, r))?,
                )?
            }
            msg::SettingsEntrySave::OP => {
                let r: msg::SettingsEntrySave = args(op, m)?;
                serde_json::to_value(
                    self.with_settings_ui(client, m, |w| settings_ui::entry_save(w, r))?,
                )?
            }
            msg::ConfigNewLine::OP => {
                let r: msg::ConfigNewLine = args(op, m)?;
                let config = self.config_of(client, m)?;
                let language = r.language.as_deref();
                let own = language.and_then(|l| config.languages.get(l));
                serde_json::to_value(msg::NewLineConfig {
                    auto_indent: crate::config::BufferConfig::resolve(&config, language)
                        .auto_indent,
                    indent: own.and_then(|l| l.indent.clone()).filter(|i| !i.is_empty()),
                    edit_rules: own
                        .map(|l| l.edit_rules.iter().map(|r| r.rule().clone()).collect())
                        .unwrap_or_default(),
                })?
            }
            // As the editor's `handle_save_setting` checks the path and
            // writes it (`persist_config_pointer`).
            msg::SettingsSave::OP => {
                let r: msg::SettingsSave = args(op, m)?;
                let layer = r.layer.clone();
                let written = self.with_settings_ui(client, m, |w| settings_ui::save(w, r))?;
                // The files hold them now: a session's value there is
                // superseded, as the editor's is.
                for pointer in &written {
                    self.session_config.saved(pointer);
                }
                if !written.is_empty() {
                    self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                }
                serde_json::to_value(
                    self.with_settings_ui(client, m, |w| settings_ui::after_save(w, &layer))?,
                )?
            }
            msg::KeymapBind::OP => {
                let r: msg::KeymapBind = args(op, m)?;
                use crate::app::keybinding_editor::helpers as kb;
                let Some(seq) = crate::input::keybindings::parse_key_seq(&r.keys) else {
                    fail!(BadRequest, "{}: not a key the editor reads", r.keys);
                };
                let chord = seq
                    .keys()
                    .iter()
                    .map(|k| crate::config::KeyPress {
                        key: kb::key_code_to_config_name(k.code()),
                        modifiers: kb::modifiers_to_config_names(k.mods()),
                    })
                    .collect();
                let single = seq.single().map(|k| (k.code(), k.mods()));
                // The keybinding editor's context for a binding of the
                // whole editor.
                let binding = kb::custom_binding(single, chord, &r.action, "normal");
                let root = self.config_root(client, m)?;
                let mut keybindings = self.client_config(client, &root).keybindings;
                let (removes, adds) = if r.remove {
                    (vec![binding], Vec::new())
                } else {
                    (Vec::new(), vec![binding])
                };
                kb::apply_keybinding_changes(&mut keybindings, &removes, adds);
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                let pointer = "/keybindings";
                crate::app::persist_config_pointer_in(
                    dirs,
                    &root,
                    pointer,
                    serde_json::to_value(&keybindings)?,
                )
                .map_err(|e| err(Code::Failed, format!("keybindings: {e}")))?;
                self.session_config.saved(pointer);
                self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                json!({})
            }
            msg::ConfigSave::OP => {
                let r: msg::ConfigSave = args(op, m)?;
                if crate::app::grants_trust(&r.path) {
                    fail!(
                        BadRequest,
                        "saveSetting({}): only the user can set workspace trust",
                        r.path
                    );
                }
                let pointer = crate::app::json_pointer_for_dot_path(&r.path);
                if !crate::app::pointer_is_a_real_setting(&r.path, &pointer, &r.value) {
                    fail!(BadRequest, "saveSetting({}): not a config setting", r.path);
                }
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                let root = self.config_root(client, m)?;
                crate::app::persist_config_pointer_in(dirs, &root, &pointer, r.value)
                    .map_err(|e| err(Code::Failed, format!("saveSetting({}): {e}", r.path)))?;
                // The file holds it now: a session's value there is
                // superseded, as the editor's is.
                self.session_config.saved(&pointer);
                self.hub.broadcast(&json!({ "ev": "settings.changed" }));
                json!({})
            }
            _ => self.named(client, m)?.dispatch(client, op, m)?,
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
    /// `root` is a folder of `machine`.
    pub fn reopened_at(&self, root: &Path, machine: &Machine) -> Option<WindowId> {
        let found = self.registered(root, registry::WorkspaceScope::LaunchDir)?;
        registry::pick_active_window_for_cwd(Some(&found), root, machine)
            .filter(|w| w.durable)
            .map(|w| w.id.clone())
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
        let mut known: HashSet<WindowId> = self
            .workspaces
            .lock()
            .unwrap()
            .values()
            .map(|s| s.meta().stable_id)
            .collect();
        let mut asleep = self.asleep.lock().unwrap();
        known.extend(asleep.values().map(|(r, _)| r.meta.stable_id.clone()));
        for e in found {
            if known.contains(&e.id) {
                continue;
            }
            let seq = self.next.fetch_add(1, Ordering::SeqCst) + 1;
            if let Some(r) = Record::found(seq, e.clone()) {
                known.insert(r.meta.stable_id.clone());
                asleep.insert(r.meta.stable_id.clone(), (r, None));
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

    /// The started workspace `id` (its `stable_id`).
    pub fn workspace(&self, id: &WindowId) -> Option<Arc<Workspace>> {
        self.workspaces.lock().unwrap().get(id).cloned()
    }

    /// Every workspace, in the order opened: the started ones, and the ones
    /// asleep (no `status`; `error` when one could not be started).
    pub fn list(&self) -> Vec<Value> {
        self.load(None);
        let sessions: Vec<Arc<Workspace>> =
            self.workspaces.lock().unwrap().values().cloned().collect();
        let mut out: Vec<(u64, Value)> = sessions.iter().map(|s| (s.seq, s.entry())).collect();
        for (r, why) in self.asleep.lock().unwrap().values() {
            out.push((r.seq, asleep_entry(r, why.as_deref())));
        }
        out.sort_by_key(|(seq, _)| *seq);
        out.into_iter().map(|(_, e)| e).collect()
    }

    pub fn folders(&self) -> Vec<String> {
        self.folders.lock().unwrap().clone()
    }

    /// Write the dock down (when there is a registry).
    fn keep_dock(&self) {
        if let Some(registry) = &self.store {
            registry.write_dock(&Dock {
                folders: self.folders(),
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
        let agents: Vec<WindowId> = self
            .asleep
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, (r, _))| r.trusted && !r.meta.resume.is_empty())
            .map(|(id, _)| id.clone())
            .collect();
        for id in agents {
            match self.wake(&id, Waker::Registry(None)) {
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
        Ok(())
    }

    /// Start asleep workspace `id`, as `waker` takes it up. One that can't
    /// be stays asleep, with why.
    fn wake(&self, id: &WindowId, waker: Waker) -> Result<Arc<Workspace>> {
        let (r, _) = self
            .asleep
            .lock()
            .unwrap()
            .remove(id)
            .ok_or_else(|| err(Code::NotFound, format!("no workspace {id} asleep")))?;
        match self.start(r.clone(), waker) {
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
                self.asleep
                    .lock()
                    .unwrap()
                    .insert(id.clone(), (r, Some(why)));
                Err(e)
            }
        }
    }

    /// Keep the documents' unsaved text of workspace `s`, just made with
    /// `config`, in the editor's recovery store beside the registry, and
    /// bring back what its root left there. A server that keeps no registry
    /// (a test's) keeps none.
    /// The trust and environment of the folder at `root`: the folder's own,
    /// as the editor keeps it ([`authority::HostEnv::for_root`]), in the
    /// registry's data directory for a server given no more of the
    /// editor's, and undecided, in memory, for one with neither.
    fn folder_env(&self, root: &Path) -> authority::HostEnv {
        match (&self.host_env.dirs, &self.store) {
            (None, Some(registry)) => self.host_env.recorded(root, &registry.data_dir),
            _ => self.host_env.for_root(root),
        }
    }

    /// Point the trust of `authority`, reached before its folder was known,
    /// at the folder `root` there, when its files are another machine's (an
    /// SSH host's): that folder's own decision, kept per host
    /// ([`workspace_trust::trust_state_dir`]), so trusting a folder here
    /// never trusts the one at the same path there, and the server's own
    /// level is never a remote folder's. A server keeping no data directory
    /// keeps the folder undecided, in memory. This machine's folders (a
    /// container's are mounted from here) get theirs from [`Self::folder_env`].
    ///
    /// [`workspace_trust::trust_state_dir`]: crate::services::workspace_trust::trust_state_dir
    fn anchor_remote_trust(&self, authority: &authority::Authority, root: &Path) {
        self.anchor_remote_trust_by(
            &authority.editor().workspace_trust,
            authority.fs().as_ref(),
            root,
        );
    }

    /// [`Self::anchor_remote_trust`] for `trust`, with the folder read
    /// through `fs` (which says which machine it is on).
    fn anchor_remote_trust_by(
        &self,
        trust: &crate::services::workspace_trust::WorkspaceTrust,
        fs: &dyn crate::model::filesystem::FileSystem,
        root: &Path,
    ) {
        if fs.trust_place().is_none() {
            return;
        }
        use crate::services::workspace_trust as wt;
        match (&self.host_env.dirs, &self.store) {
            (Some(dirs), _) => wt::anchor(trust, dirs, fs, root),
            (None, Some(registry)) => {
                let dir = wt::trust_state_dir(&registry.data_dir, fs, root);
                wt::anchor_to(trust, fs, root, wt::TrustStore::for_project_dir(&dir));
            }
            (None, None) => trust.set_root(Some(root.to_path_buf())),
        }
        if self.host_env.trust.level() == crate::services::workspace_trust::TrustLevel::Blocked {
            trust.set_level_transient(crate::services::workspace_trust::TrustLevel::Blocked);
        }
    }

    fn start_recovery(&self, s: &Arc<Workspace>, config: &Config) {
        if let Some(registry) = &self.store {
            s.start_recovery(&registry.data_dir, config);
        }
    }

    /// Reach a record's host (or take the one `waker` brings, already
    /// reached), find its root there and start following it.
    fn start(&self, r: Record, waker: Waker) -> Result<Arc<Workspace>> {
        let root = PathBuf::from(&r.root);
        // Its trust is the folder's record, read by its authority (a
        // window's own, when a window brings it): that decides
        // (`Workspace::trusted`), not what the registry kept from its last
        // session. A window's configuration is the window's too.
        let (host, window) = match waker {
            Waker::Registry(host) => (host, None),
            Waker::Window(host, config) => (Some(host), config),
        };
        let authority = match host {
            Some(h) => h,
            None => {
                // Another machine's folder starts undecided, its own decision
                // read once it is reached (not this machine's folder at that
                // path, nor its environment); this machine's (a container's
                // is mounted from here) is the folder's from the start.
                let with = match &r.meta.host {
                    crate::services::authority::SessionAuthoritySpec::RemoteAgent(_) => {
                        self.host_env.undecided_anywhere()
                    }
                    _ => self.folder_env(&root),
                };
                let authority = authority::connect_spec(&r.meta.host, &with)
                    .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?;
                self.anchor_remote_trust(&authority, &root);
                authority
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
        // A window brings a container's workspace its files, and no container
        // until its plugin has one.
        if matches!(HostSpec::of(&r.meta.host), HostSpec::Container { .. })
            && authority.editor().programs().plugin.is_some()
        {
            check_mounted(&authority, &root)?;
        }
        let ws = Arc::new(Root { root, authority });
        let (host, resume) = (r.meta.host.clone(), r.meta.resume.clone());
        let config = self.starting_config(window, &ws.root);
        let term_ids = self.term_ids(&r.meta.stable_id);
        let s = Workspace::new(
            r.seq,
            ws,
            r.meta,
            self.hub.clone(),
            &config,
            self.detection(),
            term_ids,
        );
        self.start_recovery(&s, &config);
        self.workspaces
            .lock()
            .unwrap()
            .insert(s.id.clone(), s.clone());
        s.resume_agents(&host, resume);
        Ok(s)
    }

    /// The asleep workspace at `root` (as `fs` finds it) on the host the
    /// registry keeps as `host`.
    fn asleep_at(&self, host: &SessionAuthoritySpec, fs: &Fs, root: &Path) -> Option<WindowId> {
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
            .map(|(id, _)| id.clone())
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
        // Another machine's folder is undecided until it is found there and
        // its own decision read (below); this machine's take theirs once the
        // folder is known.
        let reach = match o.host {
            HostSpec::Ssh { .. } | HostSpec::Agent => self.host_env.undecided_anywhere(),
            _ => self.host_env.own_trust(None),
        };
        let mut authority = authority::connect(&o.host, None, &reach)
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
        // Its git (a worktree made) runs under the folder's own decision.
        self.anchor_remote_trust(&authority, &root);
        let worktree = match &o.worktree {
            Some(plan) => {
                let (dir, wt) = make_worktree(&authority, &fs, &root, plan)?;
                root = dir;
                Some(wt)
            }
            None => None,
        };
        if worktree.is_some() {
            // The worktree's, which is its repository's.
            self.anchor_remote_trust(&authority, &root);
        }
        if o.host == HostSpec::Local {
            // Its own trust and environment, now that its folder is known,
            // as an editor window there gets: trusting it trusts it alone.
            authority = Arc::new(authority::Authority::local_with(&self.folder_env(&root)));
        }
        if matches!(o.host, HostSpec::Container { .. }) {
            // Its programs and terminals run at the folder, now known.
            authority = authority::connect(&o.host, Some(&root), &self.folder_env(&root))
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
        // Its agents run in it now: not one whose programs wait for their
        // container.
        let plugin = authority.editor().programs().plugin.clone();
        let same = self.open_at(&authority, plugin, &root, |s| s.ws.authority.is(&authority));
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
            (None, Some(id)) => (self.wake(&id, Waker::Registry(Some(authority)))?, false),
            (None, None) => {
                if let Some(id) = o.id {
                    if self.workspace(id).is_some() || self.asleep.lock().unwrap().contains_key(id)
                    {
                        fail!(BadRequest, "{id} is a workspace's id already");
                    }
                }
                let seq = self.next.fetch_add(1, Ordering::SeqCst) + 1;
                let mut meta = Meta::new(kept.clone().unwrap_or_default());
                if let Some(id) = o.id {
                    meta.stable_id = id.clone();
                }
                meta.name = o.name.filter(|n| !n.trim().is_empty()).map(str::to_string);
                meta.folder = o.folder.to_string();
                meta.worktree = worktree;
                let ws = Arc::new(Root { root, authority });
                let config = self.config_for(&ws.root);
                let term_ids = self.term_ids(&meta.stable_id);
                let s = Workspace::new(
                    seq,
                    ws,
                    meta,
                    self.hub.clone(),
                    &config,
                    self.detection(),
                    term_ids,
                );
                self.start_recovery(&s, &config);
                if kept.is_none() {
                    self.adopted.lock().unwrap().insert(s.id.clone());
                }
                self.workspaces
                    .lock()
                    .unwrap()
                    .insert(s.id.clone(), s.clone());
                (s, true)
            }
        };
        self.held.lock().unwrap().insert(session.id.clone());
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

    /// The open workspace at `root` on `host`'s machine whose programs are
    /// run by `plugin` ([`Workspace::plugin`]): the same folder however its
    /// path is written (a link to it, a trailing separator). Only one that is
    /// `wanted`, asked before its filesystem is.
    fn open_at(
        &self,
        host: &Authority,
        plugin: Option<AuthorityPayload>,
        root: &Path,
        wanted: impl Fn(&Workspace) -> bool,
    ) -> Option<Arc<Workspace>> {
        let canonical = |fs: &Fs, p: &Path| {
            fs.canonicalize(root::host(p).as_host_path())
                .map(PathBuf::from)
                .unwrap_or_else(|_| p.to_path_buf())
        };
        let root = canonical(&host.fs(), root);
        let on_host: Vec<Arc<Workspace>> = self
            .workspaces
            .lock()
            .unwrap()
            .values()
            .filter(|s| s.ws.authority.editor().machine == host.editor().machine)
            .filter(|s| s.plugin() == plugin && wanted(s))
            .cloned()
            .collect();
        on_host
            .into_iter()
            .find(|s| canonical(&s.ws.authority.fs(), &s.ws.root) == root)
    }

    /// The workspace open at `root` on `host` for a window to join, which
    /// reached that host itself: not one whose own connection to it is lost.
    fn joinable(
        &self,
        host: &Authority,
        plugin: Option<AuthorityPayload>,
        root: &Path,
    ) -> Option<Arc<Workspace>> {
        self.open_at(host, plugin, root, |s| s.ws.fs().is_remote_connected())
    }

    /// The workspace at `root` on `host`, a backend an editor window already
    /// reached (this machine, an SSH connection, a pod): the window
    /// is a client of it from now on, and lets it go with
    /// [`Self::release`]. One already open there (a browser's, another
    /// window's) is that workspace, so they share its documents, and the
    /// window's own backend is not needed. The window's workspace in the
    /// registry, `stable_id`, asleep, is started on the window's backend
    /// when its folder is on that machine. One that ran in a container keeps
    /// the agents it had until its programs run in one again
    /// ([`Workspace::run_programs`]).
    /// Either way the window's workspace is configured as `config` (none: as
    /// the editor loads it for the folder). A new one is not kept in the
    /// registry: it goes when its last window does. It takes the window's id, unless a workspace still
    /// started has that id (the one the window had on another backend or
    /// folder, which something else still uses): one workspace per id, so
    /// that one is left as it is and the new one gets an id of its own.
    pub fn adopt(
        &self,
        host: Arc<Authority>,
        root: PathBuf,
        stable_id: &WindowId,
        config: Option<&Config>,
    ) -> Arc<Workspace> {
        self.load(Some(&root));
        let _joining = self.joining.lock().unwrap();
        let asleep = self
            .asleep
            .lock()
            .unwrap()
            .get(stable_id)
            .map(|(r, _)| r.meta.host.clone());
        // One whose folder is on another machine sleeps on, and the window
        // has one of its own.
        let elsewhere = asleep
            .as_ref()
            .is_some_and(|kept| kept.machine() != host.editor().machine);
        // A container's window has its container only once its plugin has
        // attached it. Its own workspace, asleep or started already (for a
        // browser, or its agents), says that it is the container's before
        // that too: it shares none with a window whose programs run here.
        let own = asleep
            .clone()
            .or_else(|| self.workspace(stable_id).map(|s| s.meta().host))
            .filter(|kept| kept.machine() == host.editor().machine);
        let spec = host.editor().session_spec();
        let plugin = own.as_ref().and_then(|kept| kept.plugin());
        let plugin = plugin.or(spec.plugin());
        if let Some(session) = self.joinable(&host, plugin.cloned(), &root) {
            self.join(&session);
            return session;
        }
        if asleep.is_some() && !elsewhere {
            let id = stable_id;
            match self.wake(id, Waker::Window(host.clone(), config)) {
                Ok(session) => {
                    self.join(&session);
                    return session;
                }
                Err(e) => tracing::warn!("workspace {id}: not started for its window: {e:#}"),
            }
        }
        let config = self.starting_config(config, &root);
        let ws = Arc::new(Root {
            root,
            authority: host,
        });
        let seq = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let mut meta = Meta::new(spec);
        let taken = elsewhere || self.workspaces.lock().unwrap().contains_key(stable_id);
        meta.stable_id = if taken {
            WindowId::generate()
        } else {
            stable_id.clone()
        };
        // The host's trust, the window's, decides (`Workspace::trusted`).
        let term_ids = self.term_ids(&meta.stable_id);
        let session = Workspace::new(
            seq,
            ws,
            meta,
            self.hub.clone(),
            &config,
            self.detection(),
            term_ids,
        );
        self.start_recovery(&session, &config);
        let id = session.id.clone();
        self.adopted.lock().unwrap().insert(id.clone());
        *self.windows.lock().unwrap().entry(id.clone()).or_default() += 1;
        self.workspaces.lock().unwrap().insert(id, session.clone());
        drop(_joining);
        self.hub
            .broadcast(&json!({"ev": "workspace.added", "workspace": session.entry()}));
        session
    }

    /// Another window is a client of `workspace`, which one is already
    /// ([`Self::adopt`]), and lets it go as that one does
    /// ([`Self::release`]).
    pub fn join(&self, workspace: &Arc<Workspace>) {
        *self
            .windows
            .lock()
            .unwrap()
            .entry(workspace.id.clone())
            .or_default() += 1;
    }

    /// Whether workspace `id` stays started without an editor window on
    /// it: it was opened from the dock or taken up with its agents
    /// ([`Self::held`]), or a connected client works in it.
    fn is_held(&self, id: &WindowId) -> bool {
        self.held.lock().unwrap().contains(id) || self.hub.viewers(id) > 0
    }

    /// A window that was a client of `workspace` ([`Self::adopt`]) is
    /// gone. When it was the last, and nothing else holds the workspace
    /// ([`Self::is_held`]), what it ran there stops and its documents are
    /// forgotten: one the registry keeps goes back to sleep, listed still.
    /// The workspace is the one `adopt` gave the window, not an id: a
    /// workspace that is no longer started (the server shut down, or
    /// someone closed it) has nothing to release.
    pub fn release(&self, workspace: &Arc<Workspace>) {
        let id = &workspace.id;
        let _joining = self.joining.lock().unwrap();
        let started = self
            .workspaces
            .lock()
            .unwrap()
            .get(id)
            .is_some_and(|w| Arc::ptr_eq(w, workspace));
        if !started {
            return;
        }
        {
            let mut windows = self.windows.lock().unwrap();
            let Some(n) = windows.get_mut(id) else {
                return;
            };
            *n -= 1;
            if *n > 0 {
                return;
            }
            windows.remove(id);
        }
        // Its clients now are the server's own (the window's client, which
        // paced its recovery and its look at the files, left it before,
        // [`Self::leave`]).
        if self.is_held(id) {
            return;
        }
        let Some(session) = self.workspaces.lock().unwrap().remove(id) else {
            return;
        };
        if self.adopted.lock().unwrap().remove(id) {
            session.shutdown();
            self.hub.closed(id);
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
        self.asleep
            .lock()
            .unwrap()
            .insert(id.clone(), (record, None));
    }

    /// Close a workspace: stop everything it runs on its host and forget
    /// its documents. Their unsaved text stays in the recovery store for
    /// whoever opens it next, or goes with `discard`; refused (`unsaved`)
    /// where the workspace keeps no recovery. With `remove_worktree`, its git worktree is removed too
    /// (its branch stays). Clients viewing it are told
    /// (`workspace.removed`) and can do nothing more there. A workspace that
    /// could not be opened again is dismissed.
    pub fn close(&self, id: &WindowId, discard: bool, remove_worktree: bool) -> Result<()> {
        let asleep = self.asleep.lock().unwrap().remove(id);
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
        if self.windows.lock().unwrap().contains_key(id) {
            fail!(
                Failed,
                "{} is open in an editor window: close it there",
                session.name()
            );
        }
        // Unsaved text stays in the recovery store as the workspace stops
        // (as the editor's `close_window` keeps it): refused only where
        // nothing would keep it.
        let unsaved = session.modified();
        if unsaved > 0 && !discard && !session.keeps_unsaved() {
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
        // The person asked for it, as for making one (`open`), and as
        // there: on this machine under the server's own trust, on another
        // under the repository's own decision there (never the server's
        // level, which is no remote folder's). Asked before anything is torn
        // down, so a refusal leaves the workspace as it was.
        let remover = match (&worktree, remove_worktree) {
            (Some(wt), true) => {
                // Which machine the repository is on is the workspace's own
                // filesystem's to say (the registry keeps no host for some,
                // the agent on this machine among them).
                let live = session.ws.authority.fs();
                let host = HostSpec::of(&session.meta().host);
                let reach = if live.trust_place().is_some() {
                    self.host_env.undecided_anywhere()
                } else {
                    self.host_env.own_trust(None)
                };
                let authority = authority::connect(&host, None, &reach)
                    .map_err(|e| err(Code::Failed, format!("cannot reach the host: {e}")))?;
                self.anchor_remote_trust_by(
                    &authority.editor().workspace_trust,
                    live.as_ref(),
                    Path::new(&wt.repo),
                );
                if let crate::services::workspace_trust::SpawnDecision::Deny(_) = authority
                    .editor()
                    .workspace_trust
                    .decide("git", Some(&wt.repo))
                {
                    fail!(
                        Untrusted,
                        "removing the worktree runs git in {}: trust the folder first",
                        wt.repo
                    );
                }
                Some((authority, wt.repo.clone()))
            }
            _ => None,
        };
        self.workspaces.lock().unwrap().remove(id);
        self.held.lock().unwrap().remove(id);
        if discard {
            session.discard_recovery();
        }
        session.shutdown();
        let kept = !self.adopted.lock().unwrap().remove(id);
        if let (true, Some(registry)) = (kept, &self.store) {
            registry.remove(&session.ws.root, &session.meta().stable_id);
        }
        self.hub.closed(id);
        self.hub
            .broadcast(&json!({"ev": "workspace.removed", "workspace": id}));
        if let Some((authority, repo)) = remover {
            let root = session.ws.root.to_string_lossy().into_owned();
            git(
                &authority,
                &["-C", &repo, "worktree", "remove", "--force", &root],
                Path::new(&repo),
            )?;
        }
        Ok(())
    }

    /// An editor window saved its workspace `stable_id` in the registry,
    /// named `label`: the registry keeps it from now on (it stays listed
    /// when the window goes), under the window's name, with the server's
    /// state of it written beside the window's layout.
    pub fn window_saved(&self, stable_id: &WindowId, label: Option<&str>) {
        let Some(s) = self.workspace(stable_id) else {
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
        let gone: Vec<WindowId> = {
            let mut asleep = self.asleep.lock().unwrap();
            let ids: Vec<WindowId> = asleep
                .iter()
                .filter(|(_, (r, _))| {
                    !r.meta.host.is_remote() && registry::canonical_key(Path::new(&r.root)) == key
                })
                .map(|(id, _)| id.clone())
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

    /// A workspace's name, folder or pin.
    fn set(&self, r: msg::WorkspaceSet) -> Result<Value> {
        let id = r.workspace.clone();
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
        let entry = match self.workspace(&id) {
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

    /// The workspace request `m` of client `client` names (`workspace`):
    /// started when it is asleep, and the client works in it from now on:
    /// it gets its events, and holds it started until it goes
    /// ([`Self::drop_client`]) or leaves it ([`Self::leave`]). A request
    /// that names none, or one the server does not have, is refused.
    fn named(&self, client: u64, m: &Value) -> Result<Arc<Workspace>> {
        let Some(id) = named_in(m)? else {
            fail!(BadRequest, "name the workspace this is about (`workspace`)");
        };
        let s = match self.workspace(&id) {
            Some(s) => s,
            None if self.asleep.lock().unwrap().contains_key(&id) => {
                self.wake(&id, Waker::Registry(None))?
            }
            None => fail!(NotFound, "no workspace {id}"),
        };
        self.hub.join(client, &id)?;
        Ok(s)
    }

    /// `hello`: a new client, working in no workspace until a request of
    /// its names one; with every workspace and the dock's folders, for it to
    /// choose. The one request made before the client has an id.
    pub fn hello(&self, m: &Value) -> Result<Value> {
        let _: msg::Hello = args(msg::Hello::OP, m)?;
        let id = self.hub.register();
        // Someone watches the session already: this client attaches to it.
        let attached = self.hub.watched();
        Ok(json!({
            "client": id,
            "ordered": msg::ordered(),
            "attached": attached,
            "workspaces": self.list(),
            "folders": self.folders(),
        }))
    }

    /// Request `op` of client `client` (every request but `hello`).
    pub fn dispatch(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        // Blank text is no text.
        let failed = |e: anyhow::Error| err(Code::Failed, format!("{e:#}"));
        let text = |t: &Option<String>| {
            t.as_deref()
                .filter(|c| !c.trim().is_empty())
                .map(str::to_string)
        };
        Ok(match op {
            msg::WorkspaceOpen::OP => {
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
                    id: r.id.as_ref(),
                })?;
                // The entry is the dock's whole record of it.
                json!({ "workspace": session.entry(), "agent": agent })
            }
            // An id for a window being prepared, which its workspace takes
            // when it opens: minted here, as the editor mints one.
            msg::WindowMint::OP => {
                self.known(client)?;
                let _: msg::WindowMint = args(op, m)?;
                json!(msg::MintedWindow {
                    id: WindowId::generate()
                })
            }
            msg::WorkspaceClose::OP => {
                self.known(client)?;
                let r: msg::WorkspaceClose = args(op, m)?;
                self.close(&r.workspace, r.discard, r.remove_worktree)?;
                json!(msg::Empty {})
            }
            // What a client working in the workspace starts from.
            msg::WorkspaceHello::OP => {
                let _: msg::WorkspaceHello = args(op, m)?;
                self.named(client, m)?.hello()
            }
            msg::WorkspaceList::OP => {
                self.known(client)?;
                let _: msg::WorkspaceList = args(op, m)?;
                json!({ "workspaces": self.list(), "folders": self.folders() })
            }
            msg::WorkspaceSet::OP => {
                self.known(client)?;
                let r: msg::WorkspaceSet = args(op, m)?;
                json!({ "workspace": self.set(r)? })
            }
            msg::FolderCreate::OP => {
                self.known(client)?;
                let r: msg::FolderCreate = args(op, m)?;
                self.folder(Folder::Create(r.path))?
            }
            msg::FolderRename::OP => {
                self.known(client)?;
                let r: msg::FolderRename = args(op, m)?;
                self.folder(Folder::Rename(r.from, r.to))?
            }
            msg::FolderDelete::OP => {
                self.known(client)?;
                let r: msg::FolderDelete = args(op, m)?;
                self.folder(Folder::Delete(r.path))?
            }
            // Skins and themes: a user's own come from the named
            // workspace's host; without one, the built-in ones.
            msg::SkinList::OP => {
                self.known(client)?;
                let _: msg::SkinList = args(op, m)?;
                let session = self.named_if_any(client, m)?;
                crate::workspace_server::host::skins::list(session.as_ref().map(|s| &*s.ws))
            }
            msg::ThemeList::OP => {
                self.known(client)?;
                let _: msg::ThemeList = args(op, m)?;
                let session = self.named_if_any(client, m)?;
                crate::workspace_server::host::themes::list(session.as_ref().map(|s| &*s.ws))
            }
            msg::ThemeGet::OP => {
                self.known(client)?;
                let r: msg::ThemeGet = args(op, m)?;
                let session = self.named_if_any(client, m)?;
                crate::workspace_server::host::themes::get(
                    session.as_ref().map(|s| &*s.ws),
                    &r.key,
                )?
            }
            msg::ReleaseNotesGet::OP => {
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
            msg::HelpManualGet::OP => {
                let _: msg::HelpManualGet = args(op, m)?;
                serde_json::to_value(crate::workspace_server::host::help::manual())?
            }
            msg::LanguageOfName::OP => {
                self.known(client)?;
                let r: msg::LanguageOfName = args(op, m)?;
                let found = crate::workspace_server::host::languages::of_virtual_name(&r.name);
                serde_json::to_value(msg::NamedLanguage {
                    syntax: found.as_ref().and_then(|l| l.syntax.clone()),
                    language: found.map(|l| l.id),
                })?
            }
            msg::I18nStrings::OP => {
                self.known(client)?;
                let r: msg::I18nStrings = args(op, m)?;
                crate::i18n::embedded::ensure_registered();
                let locale = fresh_i18n::locale();
                serde_json::to_value(msg::Strings {
                    strings: fresh_i18n::strings_under(&locale, &r.prefix)
                        .into_iter()
                        .map(|(k, v)| (k.to_string(), v.to_string()))
                        .collect(),
                    rtl: fresh_core::bidi::ui_rtl(),
                })?
            }
            msg::KeysParse::OP => {
                self.known(client)?;
                let r: msg::KeysParse = args(op, m)?;
                json!(crate::workspace_server::host::settings::parse_keys(&r.keys))
            }
            // The editor's plugins, as its configuration for the client's
            // workspace enables them.
            msg::PluginsList::OP => {
                self.known(client)?;
                let r: msg::PluginsList = args(op, m)?;
                let Some(dirs) = self.directories() else {
                    fail!(Failed, "the editor's config folder cannot be found");
                };
                let config = self.config_for(&self.config_root(client, m)?);
                serde_json::to_value(crate::workspace_server::host::plugins::list(
                    &dirs,
                    &config,
                    r.file_launch,
                ))?
            }
            msg::ChromeDockOpen::OP => {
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
            msg::ImageCapture::OP => {
                let r: msg::ImageCapture = args(op, m)?;
                let viewed = self.named(client, m)?;
                let config = self.config_for(&viewed.ws.root);
                json!(crate::workspace_server::host::images::capture(
                    &viewed, &config, r
                )?)
            }
            // An image file as a picture (a plugin's `loadImageFile`), under the
            // editor's configuration for the client's workspace.
            msg::ImageLoad::OP => {
                let r: msg::ImageLoad = args(op, m)?;
                let viewed = self.named(client, m)?;
                let config = self.config_for(&viewed.ws.root);
                json!(crate::workspace_server::host::images::load(&config, r)?)
            }
            // A page a plugin lays out: its text shaped, and its PDF or
            // picture made, in the server's fonts (`typesetMeasure`,
            // `typesetRender`), and the fonts listed (`typesetFonts`).
            msg::TypesetMeasure::OP => {
                self.known(client)?;
                let r: msg::TypesetMeasure = args(op, m)?;
                let dirs = self.data_dirs()?;
                crate::workspace_server::host::typeset::call(
                    crate::workspace_server::host::typeset::Op::Measure,
                    r.request,
                    &dirs.config_dir,
                )?
            }
            msg::TypesetRender::OP => {
                self.known(client)?;
                let r: msg::TypesetRender = args(op, m)?;
                let dirs = self.data_dirs()?;
                crate::workspace_server::host::typeset::call(
                    crate::workspace_server::host::typeset::Op::Render,
                    r.request,
                    &dirs.config_dir,
                )?
            }
            msg::TypesetFonts::OP => {
                self.known(client)?;
                let _: msg::TypesetFonts = args(op, m)?;
                let dirs = self.data_dirs()?;
                crate::workspace_server::host::typeset::call(
                    crate::workspace_server::host::typeset::Op::Fonts,
                    serde_json::Value::Null,
                    &dirs.config_dir,
                )?
            }
            // The plugins' window state, kept with the client's workspace
            // in its file, where the editor's windows keep theirs.
            msg::WindowStateGet::OP => {
                self.known(client)?;
                let _: msg::WindowStateGet = args(op, m)?;
                let viewed = self.named(client, m)?;
                let stable_id = viewed.meta().stable_id;
                json!(msg::WindowState {
                    state: self
                        .window_store()?
                        .plugin_state(&viewed.ws.root, &stable_id)
                        .map_err(failed)?
                })
            }
            msg::WindowStateSet::OP => {
                self.known(client)?;
                let r: msg::WindowStateSet = args(op, m)?;
                // The named window's (`setWindowState`'s `windowId`, else
                // the active one's), kept as its own window keeps it.
                let session = self.named(client, m)?;
                let stable_id = session.meta().stable_id;
                self.window_store()?
                    .set_plugin_state(&session.ws.root, &stable_id, r.plugin, r.key, r.value)
                    .map_err(failed)?;
                json!(msg::Empty {})
            }
            // A document's view state, kept where and as the editor keeps
            // it: a file's per file, an untitled one's by its recovery
            // entry (`view_state.rs`).
            msg::ViewStateGet::OP => {
                self.known(client)?;
                let r: msg::ViewStateGet = args(op, m)?;
                let viewed = self.named(client, m)?;
                let data_dir = self.data_dirs()?.data_dir;
                let config = self.config_for(&viewed.ws.root);
                let ephemeral = &config.editor.ephemeral_file_patterns;
                json!(msg::ViewState {
                    state: viewed.view_state(r.doc, &data_dir, ephemeral)?
                })
            }
            msg::ViewStateSet::OP => {
                self.known(client)?;
                let r: msg::ViewStateSet = args(op, m)?;
                let viewed = self.named(client, m)?;
                let data_dir = self.data_dirs()?.data_dir;
                let config = self.config_for(&viewed.ws.root);
                let ephemeral = &config.editor.ephemeral_file_patterns;
                viewed.keep_view_state(r.doc, &data_dir, ephemeral, r.state)?;
                json!(msg::Empty {})
            }
            // The plugins' global state, in the editor's data folder, read
            // and written by the editor's own code (the files every editor
            // on the machine shares).
            msg::GlobalStateGet::OP => {
                self.known(client)?;
                let _: msg::GlobalStateGet = args(op, m)?;
                let data_dir = self.data_dirs()?.data_dir;
                json!(msg::GlobalState {
                    state: crate::app::plugin_global_state::read_persisted_plugin_state(
                        &crate::model::filesystem::StdFileSystem,
                        &data_dir,
                        &data_dir,
                    ),
                })
            }
            msg::GlobalStateSet::OP => {
                self.known(client)?;
                let r: msg::GlobalStateSet = args(op, m)?;
                crate::app::plugin_global_state::write_plugin_state_keys(
                    &crate::model::filesystem::StdFileSystem,
                    &self.data_dirs()?.data_dir,
                    &r.plugin,
                    [(r.key, r.value)],
                )
                .map_err(|e| err(Code::Failed, e))?;
                json!(msg::Empty {})
            }
            msg::WorkspaceForget::OP => {
                self.known(client)?;
                let r: msg::WorkspaceForget = args(op, m)?;
                self.forget(Path::new(&r.root))?;
                json!(msg::Empty {})
            }
            msg::WorkspaceSignal::OP => {
                self.known(client)?;
                let r: msg::WorkspaceSignal = args(op, m)?;
                let w = self.workspace(&r.workspace);
                let w =
                    w.ok_or_else(|| err(Code::NotFound, format!("no workspace {}", r.workspace)))?;
                let signalled = w
                    .signal(&r.signal)
                    .map_err(|e| err(Code::BadRequest, format!("{e:#}")))?;
                json!(msg::Signalled { signalled })
            }
            msg::DetectionLoad::OP => {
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
            msg::EnvGet::OP => {
                self.known(client)?;
                let r: msg::EnvGet = args(op, m)?;
                json!(msg::EnvValue {
                    value: std::env::var(&r.name).ok()
                })
            }
            // The plugins' namespaced state, in the editor's data folder,
            // read and written by the editor's own store.
            msg::PluginStateGet::OP => {
                self.known(client)?;
                let _: msg::PluginStateGet = args(op, m)?;
                let store = self.owned_store()?;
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
            }
            msg::PluginStateSet::OP => {
                self.known(client)?;
                let r: msg::PluginStateSet = args(op, m)?;
                let store = self.owned_store()?;
                let ok = match &r.value {
                    Some(v) => store.state_set(&r.namespace, &r.key, v),
                    None => store.state_delete(&r.namespace, &r.key),
                };
                json!(msg::PluginStateSetDone { ok })
            }
            // Composite buffers (a plugin's side-by-side diff), aligned and
            // navigated by the editor's own composite code, with the keymap
            // of the editor's configuration for the client's workspace;
            // their panes read documents of the workspace the client views,
            // as they are now.
            msg::CompositeCreate::OP => {
                self.known(client)?;
                let r = args(op, m)?;
                let config = self.config_for(&self.config_root(client, m)?);
                let composite = self.with_composite_docs(client, m, |docs| {
                    self.composites
                        .create(client, r, config.editor.tab_size, docs)
                })?;
                json!(msg::CompositeId { composite })
            }
            msg::CompositeView::OP => {
                self.known(client)?;
                let r = args(op, m)?;
                let config = self.config_for(&self.config_root(client, m)?);
                let keys = || crate::input::keybindings::KeybindingResolver::new(&config);
                serde_json::to_value(self.with_composite_docs(client, m, |docs| {
                    self.composites.view(client, r, keys, docs)
                })?)?
            }
            msg::CompositeSourceText::OP => {
                self.known(client)?;
                self.composites.set_source(client, args(op, m)?)?;
                json!(msg::Empty {})
            }
            msg::CompositeAlign::OP => {
                self.known(client)?;
                let r = args(op, m)?;
                self.with_composite_docs(client, m, |docs| self.composites.align(client, r, docs))?;
                json!(msg::Empty {})
            }
            msg::CompositeClose::OP => {
                let r: msg::CompositeClose = args(op, m)?;
                self.composites.close(client, r.composite);
                json!(msg::Empty {})
            }
            // The gutter of a diff stream (`setBufferDiffGutter`).
            msg::DiffGutter::OP => {
                let r: msg::DiffGutter = args(op, m)?;
                json!(crate::workspace_server::host::composites::diff_gutter(
                    &r.text
                ))
            }
            // A plugin's staging directories, in the editor's configuration
            // folder, made and removed by the editor's own store.
            msg::ScratchCreate::OP => {
                self.known(client)?;
                let r: msg::ScratchCreate = args(op, m)?;
                json!(self
                    .scratch
                    .create(client, &r.label, || self.directories())?)
            }
            msg::ScratchDiscard::OP => {
                let r: msg::ScratchDiscard = args(op, m)?;
                json!(msg::Discarded {
                    discarded: self.scratch.discard(client, &r.token),
                })
            }
            // A download into one of them, and one installed as a
            // package (a font the Export dialog fetched).
            msg::ScratchFetch::OP => {
                let r: msg::ScratchFetch = args(op, m)?;
                json!(self.scratch.fetch(client, &r)?)
            }
            msg::ScratchInstall::OP => {
                let r: msg::ScratchInstall = args(op, m)?;
                json!(msg::Installed {
                    installed: self.scratch.install(client, &r),
                })
            }
            // A plugin's file-explorer decorations and slots, kept for the
            // client, and its explorer's rows resolved with them.
            msg::ExplorerDecorations::OP => {
                let r: msg::ExplorerDecorations = args(op, m)?;
                let s = self.named(client, m)?;
                self.explorers.decorations(
                    (client, s.id.clone()),
                    &s.ws.fs(),
                    &s.ws.root,
                    r.namespace,
                    r.decorations,
                );
                json!(msg::Empty {})
            }
            msg::ExplorerSlots::OP => {
                let r: msg::ExplorerSlots = args(op, m)?;
                let s = self.named(client, m)?;
                self.explorers.slots(
                    (client, s.id.clone()),
                    &s.ws.fs(),
                    &s.ws.root,
                    r.namespace,
                    r.slots,
                );
                json!(msg::Empty {})
            }
            msg::ExplorerRows::OP => {
                let r: msg::ExplorerRows = args(op, m)?;
                let s = self.named(client, m)?;
                let mut theme =
                    crate::workspace_server::host::themes::resolved(Some(&*s.ws), &r.theme)?;
                let config = self.config_for(&s.ws.root);
                theme.chrome.use_nerd_font(config.editor.nerd_font_icons);
                json!(self.explorers.rows(
                    (client, s.id.clone()),
                    &s.ws.fs(),
                    &s.ws.root,
                    &theme,
                    r
                ))
            }
            // The editor's keymap and settings, for the workspace named (or
            // the server's folder, naming none), and the workspace's own
            // operations.
            _ => self.dispatch_settings(client, op, m)?,
        })
    }

    /// `f` with the documents client `client`'s composites read: those of
    /// the workspace request `m` names, as they are now.
    fn with_composite_docs<R>(
        &self,
        client: u64,
        m: &Value,
        f: impl FnOnce(crate::workspace_server::host::composites::Docs) -> Result<R>,
    ) -> Result<R> {
        let session = self.named(client, m)?;
        f(
            &|doc: u64, visit: &mut dyn FnMut(&mut crate::model::buffer::TextBuffer)| {
                session.with_doc_mut(doc, visit)
            },
        )
    }

    /// The workspace request `m` names, when it names one
    /// ([`Self::named`]).
    fn named_if_any(&self, client: u64, m: &Value) -> Result<Option<Arc<Workspace>>> {
        match named_in(m)? {
            Some(_) => self.named(client, m).map(Some),
            None => Ok(None),
        }
    }

    /// Where the plugins' window state is kept: with the workspaces.
    fn window_store(&self) -> Result<&Registry> {
        match &self.store {
            Some(store) => Ok(store),
            None => fail!(
                Unsupported,
                "this server keeps no workspaces: a plugin's window state has nowhere to be kept"
            ),
        }
    }

    /// The editor's folders, for its data.
    fn data_dirs(&self) -> Result<crate::config_io::DirectoryContext> {
        match self.directories() {
            Some(dirs) => Ok(dirs),
            None => fail!(Failed, "the editor's data folder cannot be found"),
        }
    }

    /// The plugins' namespaced state, in the editor's data folder, read and
    /// written by the editor's own store.
    fn owned_store(&self) -> Result<crate::services::plugins::owned_store::OwnedStore> {
        let dirs = self.data_dirs()?;
        Ok(crate::services::plugins::owned_store::OwnedStore::new(
            dirs.config_dir,
            dirs.data_dir,
        ))
    }

    fn known(&self, client: u64) -> Result<()> {
        self.hub.known(client)
    }

    /// Client `client` no longer works in workspace `id`: what it opened
    /// there is released, and it no longer holds the workspace started
    /// (an editor window's client, when its window goes).
    pub fn leave(&self, client: u64, id: &WindowId) {
        if let Some(s) = self.workspace(id) {
            s.drop_client(client);
        }
        self.hub.leave(client, id);
    }

    /// A client's event stream ended (and was not opened again in time:
    /// `http::EventStream`): it leaves each workspace it worked
    /// in ([`Self::leave`]), and it is forgotten.
    pub fn drop_client(&self, client: u64) {
        self.composites.drop_client(client);
        self.scratch.drop_client(client);
        self.explorers.drop_client(client);
        self.session_config.drop_client(client);
        for id in self.hub.joined(client) {
            self.leave(client, &id);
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

/// The workspace request `m` names (`workspace`, its `stable_id`); none
/// when it names none.
fn named_in(m: &Value) -> Result<Option<WindowId>> {
    match m.get("workspace") {
        None | Some(Value::Null) => Ok(None),
        Some(Value::String(id)) => Ok(Some(WindowId::from_string(id.as_str()))),
        Some(other) => fail!(BadRequest, "workspace {other}: not a workspace's id"),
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
        "id": r.meta.stable_id, "name": name, "label": r.meta.name, "root": r.root,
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
    // Git in a repository nobody trusts is refused (its configuration names
    // programs git runs): say so, not that it is no repository.
    if let crate::services::workspace_trust::SpawnDecision::Deny(_) = authority
        .editor()
        .workspace_trust
        .decide("git", Some(&project.to_string_lossy()))
    {
        fail!(
            Untrusted,
            "making a worktree runs git in {}: trust the folder first",
            project.display()
        );
    }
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
pub(crate) mod tests {
    use super::*;
    use crate::model::filesystem::Canonical;
    use crate::services::authority::{
        CommandWrap, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
    };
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
            seq: 7,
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

    /// The folder at `root` opened; `trusted`: and trusted, as by a person
    /// answering its trust question (`workspace.trust`).
    pub(crate) fn open(orch: &Orchestrator, root: &Path, trusted: bool) -> Arc<Workspace> {
        let s = orch
            .open(&Open::new(HostSpec::Local, root.to_str().unwrap(), trusted))
            .unwrap()
            .0;
        if trusted {
            s.dispatch(0, "workspace.trust", &json!({})).unwrap();
        }
        s
    }

    /// A client with its event stream open, and the workspace its
    /// requests name.
    pub(crate) struct C {
        pub(crate) id: u64,
        pub(crate) ws: WindowId,
    }

    /// A client of workspace `ws`, with its event stream open.
    pub(crate) fn client(
        orch: &Orchestrator,
        ws: &WindowId,
    ) -> (
        C,
        UnboundedReceiver<crate::workspace_server::host::hub::Message>,
    ) {
        let hello = orch.hello(&json!({})).unwrap();
        let id = hello["client"].as_u64().unwrap();
        let rx = orch.hub.take_stream(id).unwrap();
        (C { id, ws: ws.clone() }, rx)
    }

    impl Orchestrator {
        /// `op` of client `c`, naming its workspace unless `args` names one.
        pub(crate) fn ask(&self, c: &C, op: &str, args: &Value) -> Result<Value> {
            let mut args = args.clone();
            if let Some(o) = args.as_object_mut() {
                o.entry("workspace").or_insert_with(|| json!(c.ws));
            }
            self.dispatch(c.id, op, &args)
        }
    }

    fn wid(v: &Value) -> WindowId {
        WindowId::from_string(v.as_str().expect("an id"))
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

    /// A terminal whose program is a client reaching a shell elsewhere
    /// (`docker exec`, `ssh`: the editor says where, `place`) is named for
    /// that place: every client is told the place and the client, and the
    /// title the server gives names the place, never the client's own
    /// console title (Windows titles a console with the path of the program
    /// it started; issue #3963). A terminal here keeps its program's title.
    #[test]
    fn a_relayed_terminal_is_named_for_its_place_not_its_client() {
        let dir = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, dir.path(), true);
        let (c, mut rx) = client(&orch, &w.id);
        // The program titles its console with its own path, as a Windows
        // console is titled until its program sets another, then says it
        // is done and waits.
        let argv = json!([
            "sh",
            "-c",
            "printf '\\033]0;/bin/sh\\007'; printf ready; read x"
        ]);
        let open_term = |place: Value| {
            orch.ask(&c, "term.open", &json!({"argv": argv, "place": place}))
                .unwrap()["term"]
                .as_u64()
                .unwrap()
        };
        let (relayed, here) = (open_term(json!("Container: c1")), open_term(Value::Null));
        let mut ready = std::collections::HashSet::new();
        assert!(until(|| {
            for e in events(&mut rx) {
                let data = e["data"].as_str().unwrap_or_default();
                let bytes =
                    base64::Engine::decode(&base64::engine::general_purpose::STANDARD, data)
                        .unwrap_or_default();
                if e["ev"] == "term.data" && String::from_utf8_lossy(&bytes).contains("ready") {
                    ready.insert(e["term"].as_u64().unwrap());
                }
            }
            ready.len() == 2
        }));

        let attach = |t: u64| orch.ask(&c, "term.attach", &json!({ "term": t })).unwrap();
        assert_eq!(
            attach(relayed)["relay"],
            json!({"place": "Container: c1", "client": "sh"})
        );
        assert_eq!(attach(here)["relay"], Value::Null);
        let title = |t: u64| {
            w.status()["terminals"]
                .as_array()
                .unwrap()
                .iter()
                .find(|x| x["id"] == t)
                .unwrap()["title"]
                .clone()
        };
        assert_eq!(title(relayed), json!("[Container: c1]"));
        assert!(
            title(here).as_str().unwrap().contains("/bin/sh"),
            "{}",
            title(here)
        );
    }

    #[test]
    fn workspaces_are_isolated_from_each_other() {
        let (d1, d2) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        std::fs::write(d1.path().join("a.txt"), "one\n").unwrap();
        std::fs::write(d2.path().join("a.txt"), "two\n").unwrap();
        let orch = Orchestrator::new(None);
        let w1 = open(&orch, d1.path(), true);
        let w2 = open(&orch, d2.path(), true);
        assert_ne!(w1.id, w2.id);
        let ids: Vec<WindowId> = orch.list().iter().map(|e| wid(&e["id"])).collect();
        assert_eq!(ids, [w1.id.clone(), w2.id.clone()], "in the order opened");

        let (c1, mut rx1) = client(&orch, &w1.id);
        let (c2, mut rx2) = client(&orch, &w2.id);
        // The same relative path is each one's own file.
        let text = |c: &C| {
            let doc = orch.ask(c, "doc.open", &json!({"path": "a.txt"})).unwrap()["doc"].clone();
            orch.ask(c, "doc.text", &json!({"doc": doc, "start": 0, "end": 4}))
                .unwrap()["text"]
                .clone()
        };
        assert_eq!((text(&c1), text(&c2)), (json!(["one\n"]), json!(["two\n"])));

        // A terminal's output goes to its workspace's clients only.
        let t = orch
            .ask(&c2, "term.open", &json!({"command": "echo hi from two"}))
            .unwrap()["term"]
            .clone();
        assert!(until(|| events(&mut rx2)
            .iter()
            .any(|e| e["ev"] == "term.exit" && e["term"] == t)));
        // Everything workspace 1's client hears, kept: its status of
        // workspace 2 may come before the one asked for below, which then
        // sends nothing new.
        let mut heard1 = events(&mut rx1);
        assert!(heard1
            .iter()
            .all(|e| !e["ev"].as_str().unwrap().starts_with("term.")));
        let attach = orch.ask(&c1, "term.attach", &json!({ "term": t }));
        assert_eq!(code_of(&attach.unwrap_err()), Code::NotFound);

        // Status: each its own; every client hears every workspace's.
        let st = w1.status();
        assert_eq!(
            (st["docs"].clone(), st["viewers"].clone()),
            (json!(1), json!(1))
        );
        assert_eq!(w2.status()["terminals"][0]["state"], "exited");
        w2.publish_status();
        heard1.extend(events(&mut rx1));
        assert!(heard1
            .iter()
            .any(|e| e["ev"] == "workspace.status" && e["workspace"] == w2.id.as_str()));
    }

    /// One client works in several workspaces at once, with nothing held
    /// for it at `hello`: each request names the workspace it is about
    /// (`workspace`), the client hears the events of every workspace it
    /// works in, each tagged with that workspace's id, and a request that
    /// names none, or one the server does not have, is refused.
    #[test]
    fn a_client_works_in_every_workspace_its_requests_name() {
        let (d1, d2) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        std::fs::write(d1.path().join("a.txt"), "one\n").unwrap();
        std::fs::write(d2.path().join("a.txt"), "two\n").unwrap();
        let orch = Orchestrator::new(None);
        let w1 = open(&orch, d1.path(), true);
        let w2 = open(&orch, d2.path(), true);
        let (c, mut rx) = client(&orch, &w1.id);
        let ask_in = |ws: &WindowId, op: &str, args: Value| {
            let mut args = args;
            args["workspace"] = json!(ws);
            orch.dispatch(c.id, op, &args)
        };

        // The same relative path is the named workspace's own file.
        let text_in = |ws: &WindowId| {
            let doc = ask_in(ws, "doc.open", json!({"path": "a.txt"})).unwrap()["doc"].clone();
            ask_in(ws, "doc.text", json!({"doc": doc, "start": 0, "end": 4})).unwrap()["text"]
                .clone()
        };
        assert_eq!(
            (text_in(&w1.id), text_in(&w2.id), text_in(&w1.id)),
            (json!(["one\n"]), json!(["two\n"]), json!(["one\n"]))
        );
        assert_eq!(
            (
                w1.status()["viewers"].clone(),
                w2.status()["viewers"].clone()
            ),
            (json!(1), json!(1)),
            "the client works in both"
        );

        // Both workspaces' events reach it, each tagged with its workspace.
        let t1 =
            ask_in(&w1.id, "term.open", json!({"command": "echo one"})).unwrap()["term"].clone();
        let t2 =
            ask_in(&w2.id, "term.open", json!({"command": "echo two"})).unwrap()["term"].clone();
        let mut seen = Vec::new();
        let exited = |seen: &[Value], t: &Value, ws: &WindowId| {
            seen.iter()
                .any(|e| e["ev"] == "term.exit" && e["term"] == *t && e["workspace"] == ws.as_str())
        };
        assert!(
            until(|| {
                seen.extend(events(&mut rx));
                exited(&seen, &t1, &w1.id) && exited(&seen, &t2, &w2.id)
            }),
            "{seen:?}"
        );

        // A workspace-scoped request names a workspace the server has.
        let unknown = ask_in(
            &WindowId::from_string("ws-0-0"),
            "doc.open",
            json!({"path": "a.txt"}),
        );
        assert_eq!(code_of(&unknown.unwrap_err()), Code::NotFound);
        let unnamed = orch.dispatch(c.id, "doc.open", &json!({"path": "a.txt"}));
        assert_eq!(code_of(&unnamed.unwrap_err()), Code::BadRequest);
    }

    #[test]
    fn opening_an_open_folder_gives_its_workspace() {
        let d = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, d.path(), false);
        let (c, mut rx) = client(&orch, &w.id);
        let again = orch
            .ask(
                &c,
                "workspace.open",
                &json!({"root": d.path(), "host": {"kind": "local"}, "trusted": true}),
            )
            .unwrap();
        assert_eq!(again["workspace"]["id"], w.id.as_str());
        assert_eq!(again["workspace"]["status"]["trusted"], false, "as it was");
        assert_eq!(orch.list().len(), 1);
        assert!(events(&mut rx).iter().all(|e| e["ev"] != "workspace.added"));

        let missing = orch
            .ask(
                &c,
                "workspace.open",
                &json!({"root": d.path().join("nope")}),
            )
            .unwrap_err();
        assert_eq!(code_of(&missing), Code::NotFound);
        std::fs::write(d.path().join("f"), "").unwrap();
        let file = orch
            .ask(&c, "workspace.open", &json!({"root": d.path().join("f")}))
            .unwrap_err();
        assert_eq!(code_of(&file), Code::BadRequest);
        let agent = orch
            .ask(
                &c,
                "workspace.open",
                &json!({"root": d.path(), "agent": "sh"}),
            )
            .unwrap_err();
        assert_eq!(code_of(&agent), Code::Untrusted, "an agent needs trust");
    }

    /// A window prepared before its workspace opens has an id the server
    /// minted (`window.mint`), and the workspace opened for it takes that
    /// id (`workspace.open`'s `id`), as the editor's preparing window grows
    /// into its workspace. An id that is a workspace's already is refused;
    /// a folder open already is that workspace, with its own id.
    #[test]
    fn a_workspace_opened_for_a_prepared_window_takes_its_minted_id() {
        let (d, other) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let orch = Orchestrator::new(None);
        let w = open(&orch, other.path(), true);
        let (c, mut rx) = client(&orch, &w.id);
        let minted = wid(&orch.ask(&c, "window.mint", &json!({})).unwrap()["id"]);
        let again = wid(&orch.ask(&c, "window.mint", &json!({})).unwrap()["id"]);
        assert_ne!(minted, again, "each mint is a new id");
        assert!(orch.workspace(&minted).is_none(), "no workspace yet");

        let opened = orch
            .ask(
                &c,
                "workspace.open",
                &json!({"root": d.path(), "trusted": true, "id": minted}),
            )
            .unwrap();
        assert_eq!(opened["workspace"]["id"], minted.as_str());
        assert_eq!(
            orch.workspace(&minted).unwrap().ws.root,
            d.path().canonical().unwrap()
        );
        assert!(events(&mut rx)
            .iter()
            .any(|e| e["ev"] == "workspace.added" && e["workspace"]["id"] == minted.as_str()));

        let taken = orch
            .ask(
                &c,
                "workspace.open",
                &json!({"root": d.path().join("."), "id": again}),
            )
            .unwrap();
        assert_eq!(
            taken["workspace"]["id"],
            minted.as_str(),
            "the folder's own"
        );
        let sub = d.path().join("sub");
        std::fs::create_dir(&sub).unwrap();
        let reused = orch
            .ask(&c, "workspace.open", &json!({"root": sub, "id": w.id}))
            .unwrap_err();
        assert_eq!(code_of(&reused), Code::BadRequest);
    }

    #[test]
    fn windows_and_browsers_at_one_folder_share_its_workspace() {
        let (d, reg) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let orch = Orchestrator::new(store(reg.path()));
        let window = |orch: &Orchestrator| {
            orch.adopt(
                Arc::new(Authority::local()),
                d.path().join("."),
                &WindowId::generate(),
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
        let (c, _rx) = client(&orch, &first.id);
        let close = json!({"workspace": first.id});
        let held = orch.ask(&c, "workspace.close", &close).unwrap_err();
        assert_eq!(code_of(&held), Code::Failed, "not closed under a window");

        orch.release(&first);
        orch.release(&second);
        assert!(
            orch.workspace(&first.id).is_some(),
            "the registry keeps what a browser opened"
        );
        orch.ask(&c, "workspace.close", &close).unwrap();

        let alone = window(&orch);
        orch.release(&alone);
        assert!(
            orch.workspace(&alone.id).is_none(),
            "a window's own workspace goes with its last window"
        );
    }

    /// A window restored for a container's workspace has its files at once,
    /// and its programs on this machine until its plugin attaches it: the
    /// agents the workspace keeps wait until then, and are kept however long
    /// that is, also when they cannot be started there.
    #[test]
    fn a_containers_agents_wait_for_the_container() {
        let d = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        // A container's payload; what it runs, runs here.
        let container = |name: &str| AuthorityPayload {
            filesystem: FilesystemSpec::Local,
            spawner: SpawnerSpec::Local,
            terminal_wrapper: TerminalWrapperSpec::HostShell,
            display_label: name.into(),
            place_name: None,
            path_translation: None,
        };
        let first = container("dev-1");
        const AGENT: &str = "echo resumed; sleep 7305";
        let mut meta = Meta::new(SessionAuthoritySpec::Plugin(first));
        meta.resume = vec![AGENT.into()];
        let id = meta.stable_id.clone();
        let record = Record {
            seq: 1,
            root: d.path().to_str().unwrap().into(),
            trusted: true,
            meta,
        };
        orch.asleep
            .lock()
            .unwrap()
            .insert(id.clone(), (record, None));
        let window = |orch: &Orchestrator| {
            orch.adopt(
                Arc::new(Authority::local()),
                d.path().to_path_buf(),
                &id,
                Some(&Config::default()),
            )
        };
        let agents = |w: &Workspace| -> Vec<String> {
            let terms = w.status()["terminals"].as_array().unwrap().clone();
            terms
                .iter()
                .filter_map(|t| t["resume"].as_str().map(str::to_string))
                .collect()
        };

        let opened = window(&orch);
        assert_eq!(opened.id, id, "its own workspace");
        assert_eq!(agents(&opened), Vec::<String>::new());
        orch.release(&opened);
        assert_eq!(orch.asleep.lock().unwrap()[&id].0.meta.resume, [AGENT]);

        // Built again, it is another container.
        let opened = window(&orch);
        let here = orch.adopt(
            Arc::new(Authority::local()),
            d.path().to_path_buf(),
            &WindowId::generate(),
            Some(&Config::default()),
        );
        assert_ne!(here.id, id, "a window whose programs run here has its own");
        let programs = |name: &str| {
            let host = opened.ws.authority.editor();
            host.programs_for(Some(container(name))).unwrap()
        };
        let mut no_client = programs("dev-2");
        no_client.command_wrap = CommandWrap::Prefix(vec!["fresh-test-no-such-program".into()]);
        opened.run_programs(no_client);
        assert_eq!(agents(&opened), Vec::<String>::new());
        assert_eq!(opened.record().meta.resume, [AGENT]);

        opened.run_programs(programs("dev-3"));
        assert_eq!(agents(&opened), [AGENT]);
        assert_eq!(opened.record().meta.resume, [AGENT]);
        assert_eq!(
            opened.meta().host,
            SessionAuthoritySpec::Plugin(container("dev-3"))
        );
        assert_eq!(here.meta().host, SessionAuthoritySpec::Local);
        orch.shutdown();
    }

    /// A workspace is held started while a connected client works in it,
    /// not for good: a window's workspace two clients named stays started
    /// when its window goes while one of them is still connected, and goes
    /// with its last window once neither is. A window's own client leaves
    /// it with its window, though a clone of that client lives on.
    #[test]
    fn a_workspace_is_held_while_a_client_works_in_it() {
        let (d, reg) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let orch = Orchestrator::new(store(reg.path()));
        let window = |orch: &Orchestrator| {
            orch.adopt(
                Arc::new(Authority::local()),
                d.path().join("."),
                &WindowId::generate(),
                Some(&Config::default()),
            )
        };
        let w = window(&orch);
        assert!(!orch.is_held(&w.id), "only its window has it");
        let (c1, _rx1) = client(&orch, &w.id);
        let (c2, _rx2) = client(&orch, &w.id);
        orch.ask(&c1, "workspace.hello", &json!({})).unwrap();
        orch.ask(&c2, "workspace.hello", &json!({})).unwrap();

        orch.drop_client(c1.id);
        assert!(orch.is_held(&w.id), "the other client still works in it");
        orch.release(&w);
        assert!(
            orch.workspace(&w.id).is_some(),
            "kept started for the client working in it"
        );

        let again = window(&orch);
        assert_eq!(again.id, w.id, "a window takes it up again");
        let (own, _rx_own) = client(&orch, &w.id);
        orch.ask(&own, "workspace.hello", &json!({})).unwrap();
        orch.drop_client(c2.id);
        assert!(orch.is_held(&w.id), "the window's client works in it");
        orch.leave(own.id, &w.id);
        assert!(!orch.is_held(&w.id), "no client works in it");
        orch.release(&again);
        assert!(
            orch.workspace(&w.id).is_none(),
            "it goes with its last window"
        );
    }

    /// A window that moves to another host while a client still works in
    /// its workspace takes up a workspace of its own under a new id: the
    /// old one runs on, untouched, for its client, and letting the old one
    /// go again does nothing to the new.
    #[test]
    fn a_window_moving_host_leaves_its_old_workspace_to_whoever_works_in_it() {
        let (d, reg) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let orch = Orchestrator::new(store(reg.path()));
        let id = WindowId::generate();
        let old = orch.adopt(
            Arc::new(Authority::local()),
            d.path().join("."),
            &id,
            Some(&Config::default()),
        );
        assert_eq!(old.id, id, "the window's own workspace has its id");
        let (c, _rx) = client(&orch, &old.id);
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();

        orch.release(&old);
        let mut elsewhere = Authority::local().editor().share();
        elsewhere.machine = Machine::LocalAgent;
        let elsewhere = Authority::adopted("elsewhere".into(), elsewhere, None);
        let new = orch.adopt(elsewhere, d.path().join("."), &id, Some(&Config::default()));
        assert_ne!(new.id, id, "the id is still the old workspace's");
        assert!(
            orch.workspace(&id).is_some_and(|w| Arc::ptr_eq(&w, &old)),
            "the old workspace runs on for its client"
        );

        orch.release(&old);
        assert!(
            orch.workspace(&new.id).is_some(),
            "letting the old one go leaves the new"
        );
        orch.release(&new);
        assert!(
            orch.workspace(&new.id).is_none(),
            "the new one goes with its window"
        );
        assert!(orch.workspace(&id).is_some(), "the old one is its client's");
    }

    /// Closing a workspace ends every client's hold on it.
    #[test]
    fn closing_a_workspace_releases_its_clients_hold() {
        let d = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, d.path(), true);
        let (c, _rx) = client(&orch, &w.id);
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert!(orch.is_held(&w.id));
        assert_eq!(orch.hub.joined(c.id), std::slice::from_ref(&w.id));
        orch.ask(&c, "workspace.close", &json!({"workspace": w.id}))
            .unwrap();
        assert!(!orch.is_held(&w.id), "nothing holds it");
        assert!(orch.hub.joined(c.id).is_empty(), "the client works in none");
    }

    #[test]
    fn closing_a_workspace_stops_it_and_tells_every_client() {
        let (d1, d2) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        std::fs::write(d1.path().join("a.txt"), "a\n").unwrap();
        let orch = Orchestrator::new(None);
        let w1 = open(&orch, d1.path(), true);
        let w2 = open(&orch, d2.path(), true);
        let (c1, mut rx1) = client(&orch, &w1.id);
        let (c2, mut rx2) = client(&orch, &w2.id);
        let doc = orch
            .ask(&c1, "doc.open", &json!({"path": "a.txt"}))
            .unwrap()["doc"]
            .clone();
        orch.ask(
            &c1,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["x"]}]}),
        )
        .unwrap();
        orch.ask(&c1, "term.open", &json!({"command": "sleep 7303"}))
            .unwrap();

        let close = json!({ "workspace": w1.id });
        let e = orch.ask(&c2, "workspace.close", &close).unwrap_err();
        assert_eq!(code_of(&e), Code::Unsaved);
        orch.ask(
            &c2,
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
                .any(|e| e["ev"] == "workspace.removed" && e["workspace"] == w1.id.as_str()));
        }
        let gone = orch.ask(&c1, "fs.list", &json!({})).unwrap_err();
        assert_eq!(code_of(&gone), Code::NotFound);
        assert_eq!(orch.list().len(), 1);

        // A new client has the list, and the built-in skins; one naming
        // the closed workspace is told there is none.
        let hello = orch.hello(&json!({})).unwrap();
        assert_eq!(hello["workspaces"].as_array().unwrap().len(), 1);
        let c = C {
            id: hello["client"].as_u64().unwrap(),
            ws: w1.id.clone(),
        };
        // (The built-in skins are the web client's, embedded with it.)
        #[cfg(feature = "web")]
        assert!(
            orch.dispatch(c.id, "skin.list", &json!({})).unwrap()["skins"]
                .as_array()
                .is_some_and(|s| !s.is_empty())
        );
        assert_eq!(
            code_of(&orch.ask(&c, "fs.list", &json!({})).unwrap_err()),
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
        let orch = Orchestrator::new(None);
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
        let (c, _rx) = client(&orch, &w.id);
        orch.ask(&c, "term.input", &json!({"term": agent, "data": "y\n"}))
            .unwrap();
        assert!(until(
            || state(&w).1 == json!(format!("{name} rang the bell"))
        ));
        orch.ask(&c, "workspace.seen", &json!({})).unwrap();
        assert!(state(&w).1.is_null());
        orch.shutdown();
    }

    fn store(dir: &Path) -> Option<Registry> {
        Some(Registry::at(
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            dir.to_path_buf(),
        ))
    }

    /// `git init` in `dir`, for real: git there runs the repository's
    /// configuration, which is what trust is about.
    fn git_init(dir: &Path) {
        assert!(std::process::Command::new("git")
            .args(["init", "-q"])
            .current_dir(dir)
            .status()
            .unwrap()
            .success());
    }

    /// A folder on another machine (here the remote agent, whose files are
    /// another host's to the editor, as an SSH host's are) has a decision
    /// of its own, kept for that host: not the one of the folder at the
    /// same path on this machine, and never the server's own level (which
    /// a server in the editor's process has as Trusted).
    #[test]
    fn a_folder_on_another_machine_keeps_its_own_trust() {
        let (state, dir) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let root = dir.path().canonicalize().unwrap();
        let level = |s: &Workspace| {
            let t = s.trust_state();
            (t["level"].clone(), t["chosen"].clone())
        };
        let on_agent = |orch: &Orchestrator| {
            orch.open(&Open::new(HostSpec::Agent, root.to_str().unwrap(), false))
                .unwrap()
                .0
        };
        let orch = Orchestrator::new(store(state.path()));
        let here = open(&orch, &root, true);
        assert_eq!(level(&here), (json!("trusted"), json!(true)));
        let there = on_agent(&orch);
        assert_eq!(
            level(&there),
            (json!("restricted"), json!(false)),
            "neither this machine's folder's decision nor the server's level"
        );
        // Blocked there is that folder's alone, and kept for that host.
        there
            .dispatch(0, "workspace.trust", &json!({"level": "blocked"}))
            .unwrap();
        assert_eq!(level(&here), (json!("trusted"), json!(true)));
        orch.shutdown();
        let orch = Orchestrator::new(store(state.path()));
        assert_eq!(level(&on_agent(&orch)), (json!("blocked"), json!(true)));
        assert_eq!(
            level(&open(&orch, &root, false)),
            (json!("trusted"), json!(true))
        );
    }

    /// A worktree is made by git in the repository: on a host where nobody
    /// trusts it, that is refused, saying so (not that it is no repository).
    #[test]
    fn a_worktree_in_a_repository_nobody_trusts_there_is_refused_for_trust() {
        let (state, dir) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let root = dir.path().canonicalize().unwrap();
        git_init(&root);
        let orch = Orchestrator::new(store(state.path()));
        let e = orch
            .open(&Open {
                worktree: Some(WorktreePlan {
                    branch: Some("fix"),
                    base: None,
                }),
                ..Open::new(HostSpec::Agent, root.to_str().unwrap(), true)
            })
            .err()
            .expect("refused");
        assert_eq!(code_of(&e), Code::Untrusted, "{e}");
        assert!(e.to_string().contains("trust the folder first"), "{e}");
    }

    /// Removing a worktree on another host runs git in its repository
    /// there, under that repository's decision: refused while it is not
    /// trusted, and refused before anything is torn down, so the workspace
    /// stays as it was.
    #[test]
    fn a_worktree_removal_refused_for_trust_leaves_the_workspace() {
        let (state, dir) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let root = dir.path().canonicalize().unwrap();
        git_init(&root);
        assert!(std::process::Command::new("git")
            .args([
                "-c",
                "user.name=t",
                "-c",
                "user.email=t@example.com",
                "commit",
                "-q",
                "--allow-empty",
                "-m",
                "init",
            ])
            .current_dir(&root)
            .status()
            .unwrap()
            .success());
        let orch = Orchestrator::new(store(state.path()));
        let repo = orch
            .open(&Open::new(HostSpec::Agent, root.to_str().unwrap(), false))
            .unwrap()
            .0;
        repo.dispatch(0, "workspace.trust", &json!({})).unwrap();
        let wt = orch
            .open(&Open {
                worktree: Some(WorktreePlan {
                    branch: Some("fix"),
                    base: None,
                }),
                ..Open::new(HostSpec::Agent, root.to_str().unwrap(), true)
            })
            .expect("trusted there: the worktree is made")
            .0;
        repo.dispatch(0, "workspace.trust", &json!({"level": "restricted"}))
            .unwrap();

        let e = orch.close(&wt.id, false, true).unwrap_err();
        assert_eq!(code_of(&e), Code::Untrusted, "{e}");
        assert!(
            orch.workspace(&wt.id).is_some(),
            "refused before the workspace went"
        );
        assert!(wt.ws.root.exists(), "the worktree is still there");
        orch.shutdown();
    }

    #[test]
    fn a_plugin_sets_another_windows_state() {
        let (state, a_root, b_root) = (
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
        );
        let orch = Orchestrator::new(store(state.path()));
        let (a, b) = (
            open(&orch, a_root.path(), true),
            open(&orch, b_root.path(), true),
        );
        let (c, _rx) = client(&orch, &a.id);
        orch.ask(
            &c,
            "window_state.set",
            &json!({"plugin": "p", "key": "k", "value": 1, "workspace": b.id}),
        )
        .unwrap();
        // The named workspace's, not the client's first.
        let mine = orch.ask(&c, "window_state.get", &json!({})).unwrap();
        assert_eq!(mine["state"], json!({}));
        let (d, _rx) = client(&orch, &b.id);
        let theirs = orch.ask(&d, "window_state.get", &json!({})).unwrap();
        assert_eq!(theirs["state"], json!({"p": {"k": 1}}));
        // One the server does not hold: refused.
        let gone = orch.ask(
            &c,
            "window_state.set",
            &json!({"plugin": "p", "key": "k", "value": 1, "workspace": "ws-none"}),
        );
        assert!(gone.is_err());
        orch.shutdown();
    }

    #[test]
    fn the_registry_comes_back_after_a_restart() {
        let (state, d1, d2) = (
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
            tempfile::tempdir().unwrap(),
        );
        let kept = {
            let orch = Orchestrator::new(store(state.path()));
            let w1 = open(&orch, d1.path(), true).id.clone();
            let w2 = open(&orch, d2.path(), false).id.clone();
            let (c, mut rx) = client(&orch, &w1);
            orch.ask(&c, "folder.create", &json!({"path": "Features/Login"}))
                .unwrap();
            assert_eq!(orch.folders(), ["Features", "Features/Login"]);
            let set = json!({"workspace": w1, "name": "login fix", "folder": "Features/Login", "pinned": true});
            let e = orch.ask(&c, "workspace.set", &set).unwrap()["workspace"].clone();
            assert_eq!(
                (e["label"].clone(), e["folder"].clone(), e["pinned"].clone()),
                (json!("login fix"), json!("Features/Login"), json!(true))
            );
            let evs = events(&mut rx);
            assert!(evs.iter().any(|e| e["ev"] == "orchestrator.folders"));
            assert!(evs
                .iter()
                .any(|e| e["ev"] == "workspace.changed" && e["workspace"]["id"] == w1.as_str()));
            let nowhere = json!({"workspace": w1, "folder": "Nope"});
            assert_eq!(
                code_of(&orch.ask(&c, "workspace.set", &nowhere).unwrap_err()),
                Code::NotFound
            );
            // A folder renamed carries its subfolders and workspaces.
            orch.ask(
                &c,
                "folder.rename",
                &json!({"from": "Features", "to": "Work"}),
            )
            .unwrap();
            assert_eq!(orch.folders(), ["Work", "Work/Login"]);
            assert_eq!(orch.workspace(&w1).unwrap().meta().folder, "Work/Login");
            orch.shutdown();
            (w1, w2)
        };
        // Every workspace comes back asleep, as it was kept, under the id
        // it had.
        let orch = Orchestrator::new(store(state.path()));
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
        let (e1, e2) = (
            at(&d1.path().canonical().unwrap()),
            at(&d2.path().canonical().unwrap()),
        );
        assert_eq!(
            (
                e1["label"].clone(),
                e1["folder"].clone(),
                e1["pinned"].clone()
            ),
            (json!("login fix"), json!("Work/Login"), json!(true))
        );
        assert!(e1["status"].is_null() && e1["error"].is_null(), "asleep");
        let (w1, w2) = (wid(&e1["id"]), wid(&e2["id"]));
        assert_eq!((w1.clone(), w2.clone()), kept);
        // Named, one starts as it was.
        let (c, _rx) = client(&orch, &w1);
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert_eq!(orch.workspace(&w1).unwrap().status()["trusted"], true);
        // One that cannot be started stays asleep, with why, to retry.
        let d2_path = d2.path().to_path_buf();
        drop(d2);
        assert!(orch.wake(&w2, Waker::Registry(None)).is_err());
        let failed = orch
            .list()
            .into_iter()
            .find(|e| e["id"] == w2.as_str())
            .unwrap();
        assert!(failed["error"].as_str().unwrap().contains("not a folder"));
        std::fs::create_dir_all(&d2_path).unwrap();
        let back = orch.wake(&w2, Waker::Registry(None)).unwrap();
        assert_eq!(back.status()["trusted"], false, "as it was");
        // A new workspace's id is minted after theirs; deleting a folder
        // moves its workspaces up.
        let d3 = tempfile::tempdir().unwrap();
        assert!(open(&orch, d3.path(), false).id > w2.clone().max(w1.clone()));
        orch.ask(&c, "folder.delete", &json!({"path": "Work"}))
            .unwrap();
        assert_eq!(orch.folders(), ["Login"]);
        assert_eq!(orch.workspace(&w1).unwrap().meta().folder, "Login");
        // A workspace whose folder is gone by a start is gone from the
        // registry.
        orch.shutdown();
        std::fs::remove_dir_all(&d2_path).unwrap();
        let orch = Orchestrator::new(store(state.path()));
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

        let orch = Orchestrator::new(None);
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
        assert_eq!(
            Path::new(&wt.repo).canonical().unwrap(),
            repo.canonical().unwrap()
        );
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
        orch.close(&w.id, false, true).unwrap();
        assert!(!dir.exists());
        git(&["rev-parse", "--verify", "--quiet", &format!("{name}-1")]);
        orch.close(&w2.id, false, true).unwrap();
        let plain = open(&orch, &repo, true);
        assert_eq!(
            code_of(&orch.close(&plain.id, false, true).unwrap_err()),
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
            let orch = Orchestrator::new(store(state.path()));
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
            w.id.clone()
        };
        let orch = Orchestrator::new(store(state.path()));
        orch.restore().unwrap();
        let w = orch.workspace(&id).unwrap();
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
        let orch = Orchestrator::new(None).with_directories(dirs.clone());
        let w = open(&orch, &root, false);
        let (a, mut rx) = client(&orch, &w.id);
        let save = json!({"path": "editor.nerd_font_icons", "value": true});
        orch.ask(&a, "config.save", &save).unwrap();
        assert!(events(&mut rx)
            .iter()
            .any(|e| e["ev"] == "settings.changed"));
        let config = orch.ask(&a, "config.get", &json!({})).unwrap();
        assert_eq!(config["config"]["editor"]["nerd_font_icons"], true);
        // A path the configuration does not keep, or a value not of its
        // shape, is refused, as the editor refuses it.
        for bad in [
            json!({"path": "editor.no_such_setting", "value": true}),
            json!({"path": "editor.nerd_font_icons", "value": "yes"}),
            // Plugins can't grant trust.
            json!({"path": "workspace_trust.default_level", "value": "trusted"}),
        ] {
            let refused = orch.ask(&a, "config.save", &bad).unwrap_err();
            assert_eq!(code_of(&refused), Code::BadRequest);
        }
        // The release notes the editor was built with, as it has them.
        let notes = orch.ask(&a, "release.notes", &json!({})).unwrap();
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), false);
        let (a, _rx) = client(&orch, &w.id);
        // The manual as the editor shows it, in the buffer it names.
        let manual = orch.ask(&a, "help.manual", &json!({})).unwrap();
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
        let orch = Orchestrator::new(None).with_directories(dirs.clone());
        let w = open(&orch, &root, false);
        let (a, mut rx) = client(&orch, &w.id);

        // The editor's default, which is the platform's.
        let default = crate::config::Config::default().active_keybinding_map.0;
        let km = orch.ask(&a, "keymap.get", &json!({})).unwrap();
        assert_eq!(km["keymap"], default.as_str());
        let s = orch.ask(&a, "settings.get", &json!({})).unwrap();
        assert_eq!(s["settings"]["keymap"], default.as_str());

        assert_eq!(s["paths"]["keymap"], "active_keybinding_map");
        let set = json!({"path": "active_keybinding_map", "value": "emacs"});
        orch.ask(&a, "config.save", &set).unwrap();
        let s = orch.ask(&a, "settings.get", &json!({})).unwrap();
        assert_eq!(s["settings"]["keymap"], "emacs");
        assert!(events(&mut rx)
            .iter()
            .any(|e| e["ev"] == "settings.changed"));
        // In the user's config file, where the terminal editor reads it.
        let file = std::fs::read_to_string(dirs.config_path()).unwrap();
        assert!(file.contains("emacs"), "{file}");
        let km = orch.ask(&a, "keymap.get", &json!({})).unwrap();
        assert_eq!(km["keymap"], "emacs");
        let typed: crate::workspace_server::protocol::msg::Keymap =
            serde_json::from_value(km).unwrap();
        assert!(typed
            .bindings
            .iter()
            .any(|b| b.keys == "C-x C-s" && b.action == "save"));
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
        let orch = Orchestrator::new(None).with_directories(dirs);
        let w = open(&orch, &root, false);
        let (a, _rx) = client(&orch, &w.id);
        let (b, _rx_b) = client(&orch, &w.id);
        let shown = |config: &Value| {
            config["config"]["plugins"]["welcome_screen"]["settings"]["show_on_startup"].clone()
        };
        let get = |c: &C| orch.ask(c, "config.get", &json!({})).unwrap();

        let declared = orch
            .ask(
                &a,
                "config.declare",
                &json!({"plugin": "welcome_screen", "method": "defineConfigBoolean", "field": "show_on_startup", "options": {"default": true}}),
            )
            .unwrap();
        assert_eq!(shown(&declared), json!(true));
        let path = "plugins.welcome_screen.settings.show_on_startup";
        let set = orch
            .ask(&a, "config.set", &json!({"path": path, "value": false}))
            .unwrap();
        assert_eq!(shown(&set), json!(false));
        assert_eq!(shown(&get(&a)), json!(false));
        // Another client's session is its own.
        assert_eq!(shown(&get(&b)), Value::Null);
        // Refused as the editor refuses it: no config of that shape.
        let refused = orch.ask(
            &a,
            "config.set",
            &json!({"path": "editor.tab_size", "value": "wide"}),
        );
        assert_eq!(code_of(&refused.unwrap_err()), Code::BadRequest);

        // Saved to the user's file: the file's value from now on.
        orch.ask(&a, "config.save", &json!({"path": path, "value": true}))
            .unwrap();
        assert_eq!(shown(&get(&a)), json!(true));
        assert_eq!(shown(&get(&b)), json!(true));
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

        let orch = Orchestrator::new(None);
        let w = open(&orch, &root, true);
        let (a, _rx) = client(&orch, &w.id);
        let path = file.to_string_lossy().into_owned();
        let register = |kind: &str, git_ref: Value| {
            let r = orch
                .ask(
                    &a,
                    "baseline.register",
                    &json!({"path": path, "kind": kind, "git_ref": git_ref}),
                )
                .unwrap();
            r["baseline"].as_u64().unwrap()
        };
        let head = register("gitRef", json!("HEAD"));
        let disk = register("disk", Value::Null);
        let pair = orch
            .ask(&a, "baseline.pair", &json!({"old": head, "new": disk}))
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
        orch.ask(&a, "baseline.refresh", &json!({"baseline": disk}))
            .unwrap();
        let pair = orch
            .ask(&a, "baseline.pair", &json!({"old": head, "new": disk}))
            .unwrap();
        assert_eq!(pair["hunks"], json!([]));

        // Another client does not see them; released, they are gone.
        let (b, _rx_b) = client(&orch, &w.id);
        let other = orch.ask(&b, "baseline.pair", &json!({"old": head, "new": disk}));
        assert_eq!(code_of(&other.unwrap_err()), Code::NotFound);
        orch.ask(&a, "baseline.release", &json!({"baseline": disk}))
            .unwrap();
        let gone = orch.ask(&a, "baseline.pair", &json!({"old": head, "new": disk}));
        assert_eq!(code_of(&gone.unwrap_err()), Code::NotFound);
        orch.shutdown();
    }

    #[test]
    fn enter_reads_a_languages_edit_rules_from_the_configuration() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        // Markdown's list continuation is its configured edit rules.
        let r = orch
            .ask(&a, "config.new_line", &json!({"language": "markdown"}))
            .unwrap();
        assert!(r["auto_indent"].is_boolean(), "{r}");
        assert!(!r["edit_rules"].as_array().unwrap().is_empty(), "{r}");
        // No language: none, and no indent patterns of its own.
        let r = orch.ask(&a, "config.new_line", &json!({})).unwrap();
        assert_eq!(r["edit_rules"], json!([]));
        assert_eq!(r["indent"], Value::Null);
        orch.shutdown();
    }

    #[test]
    fn keys_are_read_as_the_editor_reads_a_bindings_keys() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let r = orch
            .ask(
                &a,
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let r = orch.ask(&a, "keymap.get", &json!({})).unwrap();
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let r = orch.ask(&a, "config.get", &json!({})).unwrap();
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        // The editor's own words, as `t!` finds them.
        let r = orch
            .ask(&a, "i18n.strings", &json!({"prefix": "lsp."}))
            .unwrap();
        let strings = r["strings"].as_object().unwrap();
        assert!(strings.contains_key("lsp.no_references"), "{r}");
        assert!(strings.keys().all(|k| k.starts_with("lsp.")), "{r}");
        // A file the project's .editorconfig names: its indentation.
        let c = tmp.path().join("x.c").to_string_lossy().into_owned();
        let r = orch
            .ask(
                &a,
                "config.indentation",
                &json!({"path": c, "language": "c"}),
            )
            .unwrap();
        assert_eq!(r, json!({"tab_size": 8, "use_tabs": true}));
        // No file: the configuration's.
        let config = orch.ask(&a, "config.get", &json!({})).unwrap();
        let editor = &config["config"]["editor"];
        let r = orch.ask(&a, "config.indentation", &json!({})).unwrap();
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let doc =
            |path: &str| orch.ask(&a, "doc.open", &json!({ "path": path })).unwrap()["doc"].clone();
        let (left, right) = (doc("a.txt"), doc("b.txt"));
        orch.ask(
            &a,
            "doc.edit",
            &json!({"doc": right, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["zero\n"]}]}),
        )
        .unwrap();
        let got = orch
            .ask(&a, "doc.compare", &json!({"left": left, "right": right}))
            .unwrap();
        // The live text, edits included, read at the documents' versions.
        let want =
            fresh_core::diff::compare(b"one\ntwo\nthree\n", b"zero\none\nTWO\nthree\nfour\n", 0, 1);
        assert_eq!(got, serde_json::to_value(&want).unwrap());
        assert_eq!(got["rightVersion"], 1);
        assert!(!want.hunks.is_empty());

        let binary = orch.ask(
            &a,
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
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let doc = orch.ask(&a, "doc.open", &json!({"path": "a.txt"})).unwrap()["doc"].clone();
        let unsaved = || orch.ask(&a, "doc.unsaved", &json!({"doc": doc})).unwrap();
        assert_eq!(unsaved()["ranges"], json!([]));
        orch.ask(
            &a,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 4, "text": ["TWO "]}]}),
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
        orch.ask(&a, "doc.save", &json!({"doc": doc})).unwrap();
        assert_eq!(unsaved()["ranges"], json!([]));
        orch.shutdown();
    }

    #[test]
    fn a_virtual_buffers_language_is_the_file_its_name_stands_for() {
        let tmp = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let w = open(&orch, tmp.path(), true);
        let (a, _rx) = client(&orch, &w.id);
        let of = |name: &str| {
            orch.ask(&a, "language.of_name", &json!({ "name": name }))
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
        let orch = Orchestrator::new(None).with_directories(dirs.clone());
        let w = open(&orch, &root, true);
        let (a, _rx) = client(&orch, &w.id);
        let doc = orch.ask(&a, "doc.open", &json!({"path": "a.rs"})).unwrap()["doc"].clone();
        let get = || {
            orch.ask(&a, "view_state.get", &json!({"doc": doc}))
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
        orch.ask(&a, "view_state.set", &json!({"doc": doc, "state": state}))
            .unwrap();
        // In the editor's own per-file store, where the terminal editor
        // reads it when it opens the file; the fold's header text taken
        // from the document.
        let kept = crate::workspace::PersistedFileWorkspace::load_in(
            &dirs.data_dir,
            &Machine::ThisComputer,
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
        orch.ask(
            &a,
            "doc.edit",
            &json!({"doc": doc, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["// a\n// b\n"]}]}),
        )
        .unwrap();
        let got = get();
        assert_eq!(got["folds"][0]["header_line"], 6);
        assert_eq!(got["folds"][0]["end_line"], 7);
        // The header's text gone: the fold is dropped, not put on other text.
        let at = "// a\n// b\nfn a() {\n    x\n}\n\n".len();
        orch.ask(
            &a,
            "doc.edit",
            &json!({"doc": doc, "base": 1, "ops": [{"t": "del", "pos": at, "len": "fn b() {".len()}, {"t": "ins", "pos": at, "text": ["struct S {"]}]}),
        )
        .unwrap();
        // No folds kept: the editor leaves the field out.
        assert_eq!(get().get("folds"), None);

        // Positions past the end are brought within the text.
        let state = json!({"cursor": {"position": 10_000}, "scroll": {"top_byte": 10_000}});
        orch.ask(&a, "view_state.set", &json!({"doc": doc, "state": state}))
            .unwrap();
        let len = text.len() + "// a\n// b\n".len() + "struct S {".len() - "fn b() {".len();
        assert_eq!(get()["cursor"]["position"], len);
        assert_eq!(get()["scroll"]["top_byte"], len);

        // An untitled document's is its own, kept while it is (and by its
        // recovery entry: `recovery.rs`), brought within its text.
        let untitled = orch.ask(&a, "doc.new", &json!({})).unwrap()["doc"].clone();
        let none = orch
            .ask(&a, "view_state.get", &json!({"doc": untitled}))
            .unwrap();
        assert!(none["state"].is_null());
        orch.ask(
            &a,
            "doc.edit",
            &json!({"doc": untitled, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["one\ntwo\n"]}]}),
        )
        .unwrap();
        orch.ask(
            &a,
            "view_state.set",
            &json!({"doc": untitled, "state": {"cursor": {"position": 6, "anchor": 4}, "scroll": {"top_byte": 400}}}),
        )
        .unwrap();
        let got = orch
            .ask(&a, "view_state.get", &json!({"doc": untitled}))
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
        let orch = Orchestrator::new(None).with_directories(dirs);
        let w = open(&orch, &root, false);
        let (a, _rx) = client(&orch, &w.id);

        let listed = orch.ask(&a, "plugins.list", &json!({})).unwrap();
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
