//! Workspace Trust — gate process execution by a per-project trust level.
//!
//! A freshly opened project may contain attacker-controlled content that
//! only becomes dangerous when *executed*: a repo-placed `./.venv/bin/python`,
//! a `.envrc`, a project's analyzers/build commands. Workspace Trust is the
//! single gate that decides, per workspace, whether such content may run.
//!
//! There are three levels (see `docs/internal/remote-env-manager-design.md`):
//!
//! - [`TrustLevel::Restricted`] (the eventual default): no repo-controlled
//!   code runs. A spawn whose **explicit executable path** resolves inside the
//!   workspace is refused; ordinary spawns of system/user tools (a bare command
//!   name resolved via `$PATH`) proceed. Env managers do not activate, so no
//!   repo `bin/` is ever prepended to `PATH` — which is why a bare name is
//!   safe to allow.
//! - [`TrustLevel::Trusted`]: every spawn is allowed.
//! - [`TrustLevel::Blocked`]: every spawn fails.
//!
//! ## Enforcement point
//!
//! Every editor primitive that runs a child — the integrated terminal, LSP
//! server spawn, plugin `spawnProcess`, formatters, find-in-files — routes
//! through the active [`Authority`](crate::services::authority::Authority)'s
//! [`ProcessSpawner`] / [`LongRunningSpawner`]. Wrapping those two spawners is
//! therefore the one place that covers all of them with no per-caller
//! cooperation. [`Authority::with_trust`](crate::services::authority::Authority::with_trust)
//! installs the wrappers; the server calls it once per editor build.
//!
//! The integrated terminal is the exception: it opens its PTY directly, not
//! through those spawners, so it checks the level itself and refuses to start
//! (or restores without a process) when Blocked. Under Restricted it still
//! runs the user's own shell.
//!
//! `editor.spawnHostProcess` (plugin internals that must run on the host,
//! e.g. `devcontainer up`) bypasses the authority spawner, so it can't be
//! caught at this choke-point; it consults [`WorkspaceTrust::decide`]
//! directly at its call site instead, so the level still applies there.
//!
//! ## Projects
//!
//! A decision is a project's: the git repository around a folder, else the
//! nearest folder with project files. The workspace's own governs what runs
//! in it. A file opened from another project makes that project known here
//! ([`WorkspaceTrust::opened`]), and what works on it (a language server, git,
//! a formatter) goes by that project's decision. Repositories no file was
//! opened from (the Orchestrator's, a plugin's checkout) go by the
//! workspace's.
//!
//! ## What this does *not* yet cover
//!
//! The interactive "prompt each time" sub-mode of Blocked (ask before each
//! spawn rather than failing outright) is not implemented; Blocked currently
//! always fails. That sub-mode needs an async UI round-trip from the spawn
//! site and lands later; this module is the enforcement core it builds on.

use fresh_editor_core::model::host_path::AsHostPath;
use std::collections::HashMap;
use std::io;
use std::path::{Component, Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, RwLock};

use crate::config::DefaultTrustLevel;
use crate::services::remote::SpawnError;

/// Per-workspace trust level.
///
/// `Default` is [`TrustLevel::Restricted`] — the safe choice for any
/// never-decided project, and the value persisted state should fall back to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum TrustLevel {
    /// No repo-controlled execution; system/user tools still run.
    #[default]
    Restricted,
    /// Full execution.
    Trusted,
    /// No execution at all.
    Blocked,
}

impl TrustLevel {
    fn from_u8(v: u8) -> Self {
        match v {
            1 => TrustLevel::Trusted,
            2 => TrustLevel::Blocked,
            // 0 and any unexpected value fall back to the safe default.
            _ => TrustLevel::Restricted,
        }
    }

    fn as_u8(self) -> u8 {
        match self {
            TrustLevel::Restricted => 0,
            TrustLevel::Trusted => 1,
            TrustLevel::Blocked => 2,
        }
    }

    /// Stable lowercase name, matching the serde representation. Used to
    /// surface the level to plugins via the state snapshot.
    pub fn as_str(self) -> &'static str {
        match self {
            TrustLevel::Restricted => "restricted",
            TrustLevel::Trusted => "trusted",
            TrustLevel::Blocked => "blocked",
        }
    }
}

/// Outcome of consulting [`WorkspaceTrust::decide`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SpawnDecision {
    /// The spawn may proceed.
    Allow,
    /// The spawn is refused; the string is a user-facing reason.
    Deny(String),
}

/// Shared, interior-mutable trust state for one workspace.
///
/// Held behind an `Arc` by the server (so the daemon owns the level)
/// and by the guarding spawners (so they read the current level on every
/// spawn). The workspace root is mutable because a session can change its
/// working directory in place.
pub struct WorkspaceTrust {
    /// Normalized workspace roots a spawn is checked against: the working
    /// directory as given, plus its canonical form (they differ when the
    /// path traverses a symlink, e.g. `/tmp` → `/private/tmp` on macOS).
    /// A spawn inside *either* counts as inside the workspace.
    roots: RwLock<Vec<PathBuf>>,
    /// The workspace root as given. `None` when no working directory is known.
    root: RwLock<Option<PathBuf>>,
    level: AtomicU8,
    /// How many times the level has changed: a level seen again after
    /// changes in between is told apart from one that never changed
    /// ([`Self::level_changes`]).
    level_changes: std::sync::atomic::AtomicU64,
    /// Whether the level is one a person chose (the trust dialog, a trust
    /// command, a recorded choice), not the Restricted stand-in of a folder
    /// nobody has decided about yet. An undecided folder is asked about when
    /// something first needs trust ([`Self::request`]).
    chosen: AtomicBool,
    /// On-disk persistence for *this* project (a per-project file). `None`
    /// for in-memory instances (e.g. tests); when present, [`Self::set_level`]
    /// writes the decision through. Swapped via [`Self::set_store`] when the
    /// working directory changes.
    store: RwLock<Option<TrustStore>>,
    /// What was refused because nobody has decided about this folder yet
    /// ("git", a language server's name), oldest first, each once. Kept until
    /// a person decides or puts the question off, so every client of the
    /// folder can ask it ([`Self::questions`]), one that comes later too:
    /// trust is asked for when something needs it, not when a folder opens.
    requests: std::sync::Mutex<Vec<String>>,
    /// The other projects files were opened from here.
    projects: std::sync::Mutex<Projects>,
    /// The user put the question off ("Not now" on the prompt): the folder
    /// stays undecided and Restricted, and isn't asked about again in this
    /// session. The status bar's trust button still asks.
    not_now: AtomicBool,
    /// The folder is on another machine (an SSH host, a pod): whether git
    /// would find a repository there cannot be told from this machine's
    /// disk, so under Restricted git is refused there wherever it runs.
    remote: AtomicBool,
    /// Told of every change of the level, of whether a person chose it, and
    /// of what is wanted ([`Self::on_change`]): each client of the folder
    /// shows the question, or stops showing it, as the trust is now.
    observers: std::sync::Mutex<Vec<Observer>>,
}

/// One of [`WorkspaceTrust::on_change`]'s: false once it is done with (what
/// it told has gone), and it is dropped.
type Observer = Arc<dyn Fn(&WorkspaceTrust) -> bool + Send + Sync>;

/// The projects other than the workspace's that files were opened from.
#[derive(Default)]
struct Projects {
    /// [`DECISIONS`] when the rest was worked out.
    made: u64,
    /// The project of the files in a folder; `None`: the workspace's trust.
    by_dir: HashMap<PathBuf, Option<PathBuf>>,
    known: Vec<Known>,
    /// How many times one of their levels has changed, and how many of those
    /// took trust away.
    changes: (u64, u64),
}

/// One of [`Projects`].
struct Known {
    folder: PathBuf,
    /// `folder` as paths in it may start ([`compute_roots`]).
    roots: Vec<PathBuf>,
    store: TrustStore,
    level: TrustLevel,
    chosen: bool,
    /// Whether the user opened a file of it, and didn't only follow a
    /// definition into it: only then are they asked about it.
    asks: bool,
    put_off: bool,
    wanted: Vec<String>,
}

impl Projects {
    /// Read the decisions again if any was made since. Whether a level
    /// changed.
    fn refresh(&mut self) -> bool {
        let made = decisions_made();
        if self.made == made {
            return false;
        }
        self.made = made;
        self.by_dir.clear();
        let (mut changed, mut lowered) = (false, false);
        for known in &mut self.known {
            let level = known.store.level();
            changed |= level != known.level;
            lowered |= level != known.level && known.level == TrustLevel::Trusted;
            known.level = level;
            known.chosen = known.store.is_chosen();
            if known.chosen {
                known.wanted.clear();
            }
        }
        if changed {
            self.changes.0 += 1;
            self.changes.1 += u64::from(lowered);
        }
        changed
    }

    /// The project around `dir`, of the known ones, the nearest: unless the
    /// workspace, at `own_roots`, is nearer.
    fn around(&self, dir: &Path, own_roots: &[PathBuf]) -> Option<usize> {
        let depth = |roots: &[PathBuf]| {
            roots
                .iter()
                .filter(|r| path_is_within(dir, r))
                .map(|r| r.components().count())
                .max()
        };
        let own = depth(own_roots);
        let nearest = self
            .known
            .iter()
            .enumerate()
            .filter_map(|(i, k)| Some((depth(&k.roots)?, i)))
            .max()?;
        (own.is_none_or(|own| nearest.0 > own)).then_some(nearest.1)
    }
}

/// A question that waits for the user: whether to trust `folder`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Question {
    pub folder: PathBuf,
    /// Whether it is about the workspace's own project.
    pub own: bool,
    /// What wants to run.
    pub programs: Vec<String>,
}

/// The trust of a project other than the workspace's, for its clients and
/// plugins.
pub type ProjectTrust = fresh_core::api::ProjectTrust;

impl WorkspaceTrust {
    /// Build in-memory trust state (no persistence) for `root` at `level`.
    pub fn new(root: Option<PathBuf>, level: TrustLevel) -> Self {
        Self::build(root, level, None)
    }

    /// Build trust state backed by `store` (a per-project trust file), so
    /// [`Self::set_level`] persists the decision for this workspace.
    #[cfg(test)]
    pub fn new_persistent(root: Option<PathBuf>, level: TrustLevel, store: TrustStore) -> Self {
        Self::build(root, level, Some(store))
    }

    /// A permissive, in-memory trust with no workspace root — every spawn is
    /// allowed. Used as the placeholder authority before the real trust is
    /// installed at boot, and by tests/fixtures that don't exercise gating.
    pub fn permissive() -> Self {
        Self::new(None, TrustLevel::Trusted)
    }

    /// Build a **per-session** trust handle for `root`, backed by the on-disk
    /// `store` (the *owning repo's* — see [`trust_owner_root`]), adopting
    /// whatever level the user previously recorded for it (else their default
    /// level, else Restricted). Each session owns one of
    /// these, so trusting one project never raises the live trust level
    /// another open session's spawns are gated against — they read distinct
    /// handles. The shared "remember this folder" registry is the per-project
    /// store itself. See `docs/internal/PER_SESSION_BACKENDS_DESIGN.md`.
    pub fn for_session(root: &Path, store: TrustStore) -> Arc<Self> {
        let trust = Self::new(Some(root.to_path_buf()), TrustLevel::Restricted);
        // `set_store` adopts the project's persisted level, or leaves an
        // undecided project Restricted and undecided: what the folder holds
        // today says nothing about what it holds after the next `git pull`,
        // so nothing is trusted on a person's behalf. The question is asked
        // when something first needs it (see [`Self::questions`]).
        trust.set_store(Some(store));
        Arc::new(trust)
    }

    fn build(root: Option<PathBuf>, level: TrustLevel, store: Option<TrustStore>) -> Self {
        Self {
            roots: RwLock::new(compute_roots(root.clone())),
            root: RwLock::new(root),
            level: AtomicU8::new(level.as_u8()),
            level_changes: std::sync::atomic::AtomicU64::new(0),
            // A level given at construction is the caller's decision (a
            // test, the permissive placeholder); a store, when attached,
            // replaces it with what was recorded.
            chosen: AtomicBool::new(true),
            store: RwLock::new(store),
            requests: std::sync::Mutex::new(Vec::new()),
            projects: Default::default(),
            not_now: AtomicBool::new(false),
            remote: AtomicBool::new(false),
            observers: std::sync::Mutex::new(Vec::new()),
        }
    }

    /// Say whether the folder is on another machine ([`Self::is_remote`]).
    pub fn set_remote(&self, remote: bool) {
        self.remote.store(remote, Ordering::Relaxed);
    }

    /// Whether the folder is on another machine: under Restricted, git is
    /// refused there wherever it runs.
    pub fn is_remote(&self) -> bool {
        self.remote.load(Ordering::Relaxed)
    }

    /// Current trust level.
    pub fn level(&self) -> TrustLevel {
        TrustLevel::from_u8(self.level.load(Ordering::Relaxed))
    }

    fn store_level(&self, level: TrustLevel) {
        if self.level.swap(level.as_u8(), Ordering::Relaxed) != level.as_u8() {
            self.level_changes.fetch_add(1, Ordering::Relaxed);
        }
    }

    /// How many times the level has changed so far. Whoever follows the
    /// level by looking at it now and then (the terminal editor's loop)
    /// compares this too, so a change and back (Trusted, Restricted,
    /// Trusted) between two looks is not missed.
    pub fn level_changes(&self) -> u64 {
        self.level_changes.load(Ordering::Relaxed)
    }

    /// Set the trust level. Takes effect on the next spawn — no rebuild
    /// required (the guarding spawners read this live). When the instance is
    /// persistent, the decision is written through to disk for this workspace.
    pub fn set_level(&self, level: TrustLevel) {
        self.store_level(level);
        self.chosen.store(true, Ordering::Relaxed);
        self.clear_requests();
        if let Ok(store) = self.store.read() {
            if let Some(store) = store.as_ref() {
                if let Err(e) = store.record(level) {
                    tracing::warn!("workspace trust: failed to persist level: {e}");
                }
            }
        }
        self.changed();
    }

    /// Set the in-memory level WITHOUT persisting. Used to seed an
    /// "initial level" while we wait for the user to explicitly choose
    /// (e.g., the open-time trust modal): the gate consults this level
    /// for any spawn that happens while the modal is up, but if the
    /// user cancels (quits) without picking a row, the on-disk store
    /// stays undecided and the modal fires again next open.
    pub fn set_level_transient(&self, level: TrustLevel) {
        self.store_level(level);
        self.chosen.store(false, Ordering::Relaxed);
        self.changed();
    }

    /// Whether the current level is one a person chose rather than the
    /// stand-in of an undecided folder (see the `chosen` field).
    pub fn is_chosen(&self) -> bool {
        self.chosen.load(Ordering::Relaxed)
    }

    /// Note that `what` (a program's name) was refused because nobody has
    /// decided about this folder yet, so the editor asks. Nothing is noted
    /// once a person has decided, either way: "keep restricted" is an answer.
    pub fn request(&self, what: &str) {
        if self.is_chosen()
            || self.level() != TrustLevel::Restricted
            || self.not_now.load(Ordering::Relaxed)
        {
            return;
        }
        let added = match self.requests.lock() {
            Ok(mut requests) if !requests.iter().any(|r| r == what) => {
                requests.push(what.to_string());
                true
            }
            _ => false,
        };
        if added {
            self.changed();
        }
    }

    /// Stop asking in this session: the user put the question off. Refusals
    /// go on; the folder stays undecided.
    pub fn not_now(&self) {
        self.not_now.store(true, Ordering::Relaxed);
        self.clear_requests();
        self.changed();
    }

    /// Whether the question was put off for this session ([`Self::not_now`]).
    pub fn is_put_off(&self) -> bool {
        self.not_now.load(Ordering::Relaxed)
    }

    /// Everything refused for want of a decision and not answered yet,
    /// oldest first: what a client of the folder names when it asks. Empty
    /// once a person has decided or put the question off.
    pub fn wanted(&self) -> Vec<String> {
        if self.is_chosen() {
            return Vec::new();
        }
        self.requests.lock().map(|r| r.clone()).unwrap_or_default()
    }

    /// Call `observer` after every change of the level, of whether a person
    /// chose it, and of what is wanted, until it returns false. It is called
    /// on the thread that made the change, with no lock of this trust held.
    pub fn on_change(&self, observer: impl Fn(&WorkspaceTrust) -> bool + Send + Sync + 'static) {
        if let Ok(mut observers) = self.observers.lock() {
            observers.push(Arc::new(observer));
        }
    }

    /// Make `level` the user's default for every undecided folder, in their
    /// config and here. Whether it was saved.
    pub fn save_default(&self, level: TrustLevel) -> bool {
        let dirs = self
            .store
            .read()
            .ok()
            .and_then(|s| s.as_ref().and_then(|s| s.dirs.clone()));
        let root = self.root.read().ok().and_then(|r| r.clone());
        let saved = match (dirs, root) {
            (Some(dirs), Some(root)) => save_default_level(&dirs, &root, level).is_some(),
            _ => false,
        };
        if saved {
            self.set_default(level);
        }
        saved
    }

    /// The folder the workspace's own decision is about: its project's.
    pub fn folder(&self) -> Option<PathBuf> {
        let decided = self
            .store
            .read()
            .ok()
            .and_then(|s| s.as_ref().and_then(|s| s.folder.clone()));
        decided.or_else(|| self.root.read().ok().and_then(|r| r.clone()))
    }

    /// The questions that wait for the user, the workspace's own first.
    pub fn questions(&self) -> Vec<Question> {
        let mut questions = Vec::new();
        let programs = self.wanted();
        if !programs.is_empty() {
            questions.push(Question {
                folder: self.folder().unwrap_or_default(),
                own: true,
                programs,
            });
        }
        if self.level() != TrustLevel::Blocked {
            questions.extend(
                self.projects()
                    .known
                    .iter()
                    .filter(|k| (!k.wanted.is_empty()))
                    .map(|k| Question {
                        folder: k.folder.clone(),
                        own: false,
                        programs: k.wanted.clone(),
                    }),
            );
        }
        questions
    }

    /// The other projects files were opened from here, and their trust.
    pub fn other_projects(&self) -> Vec<ProjectTrust> {
        if self.level() == TrustLevel::Blocked {
            return Vec::new(); // as `of`: the workspace's answers for all
        }
        self.projects()
            .known
            .iter()
            .map(|k| ProjectTrust {
                folder: k.folder.to_string_lossy().into_owned(),
                level: k.level.as_str().to_string(),
                chosen: k.chosen,
            })
            .collect()
    }

    /// How many times another project's level has changed, as
    /// [`Self::level_changes`] counts the workspace's, and how many of those
    /// took trust away.
    pub fn project_changes(&self) -> (u64, u64) {
        self.projects().changes
    }

    fn projects(&self) -> std::sync::MutexGuard<'_, Projects> {
        let mut projects = self
            .projects
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        projects.refresh();
        projects
    }

    /// A file in `dir` was opened. Its project, if not the workspace's, is
    /// known from now on. `asks`: the user opened it, rather than following a
    /// definition there, and may be asked about its project.
    pub fn opened(&self, fs: &dyn crate::model::filesystem::FileSystem, dir: &Path, asks: bool) {
        let Some(folder) = self.look_up(fs, dir).filter(|_| asks) else {
            return;
        };
        for known in &mut self.projects().known {
            if known.folder == folder {
                known.asks = true;
            }
        }
    }

    /// The trust of the project the files in `dir` belong to: the
    /// workspace's own, which also covers what is inside it, unless another
    /// decision is nearer; else that of the project around `dir`, whose
    /// folder is `other`. A workspace the user Blocked runs nothing for any.
    pub fn of(&self, fs: &dyn crate::model::filesystem::FileSystem, dir: &Path) -> FilesTrust {
        if self.level() == TrustLevel::Blocked {
            return self.own_trust();
        }
        self.look_up(fs, dir)
            .and_then(|folder| self.trust_of_known(&folder))
            .unwrap_or_else(|| self.own_trust())
    }

    /// The project of the files in `dir`, made known; `None`: the workspace's
    /// trust governs them.
    fn look_up(
        &self,
        fs: &dyn crate::model::filesystem::FileSystem,
        dir: &Path,
    ) -> Option<PathBuf> {
        if let Some(found) = self.projects().by_dir.get(dir) {
            return found.clone();
        }
        // Looked for with nothing locked: `fs` can be far away.
        let store = self.other_store(fs, dir);
        let folder = store.as_ref().and_then(|s| s.folder.clone());
        let mut projects = self.projects();
        projects.by_dir.insert(dir.to_path_buf(), folder.clone());
        if let (Some(store), Some(folder)) = (store, &folder) {
            if !projects.known.iter().any(|k| k.folder == *folder) {
                projects.known.push(Known {
                    folder: folder.clone(),
                    roots: compute_roots(Some(folder.clone())),
                    level: store.level(),
                    chosen: store.is_chosen(),
                    store,
                    asks: false,
                    put_off: false,
                    wanted: Vec::new(),
                });
                drop(projects);
                self.changed();
            }
        }
        folder
    }

    /// [`Self::of`] for a folder whose project is known by now.
    pub fn of_known(&self, dir: &Path) -> FilesTrust {
        if self.level() == TrustLevel::Blocked {
            return self.own_trust();
        }
        let folder = {
            let roots = self.roots.read().map(|r| r.clone()).unwrap_or_default();
            let projects = self.projects();
            projects
                .around(&lexical_normalize(dir), &roots)
                .map(|i| projects.known[i].folder.clone())
        };
        folder
            .and_then(|f| self.trust_of_known(&f))
            .unwrap_or_else(|| self.own_trust())
    }

    /// The trust of the workspace's own project.
    pub fn own_trust(&self) -> FilesTrust {
        FilesTrust {
            level: self.level(),
            undecided: !self.is_chosen(),
            other: None,
        }
    }

    fn trust_of_known(&self, folder: &Path) -> Option<FilesTrust> {
        let projects = self.projects();
        let known = projects.known.iter().find(|k| k.folder == folder)?;
        Some(FilesTrust {
            level: known.level,
            undecided: !known.chosen,
            other: Some(known.folder.clone()),
        })
    }

    /// The decision that governs the files in `dir`, when it isn't the
    /// workspace's own.
    fn other_store(
        &self,
        fs: &dyn crate::model::filesystem::FileSystem,
        dir: &Path,
    ) -> Option<TrustStore> {
        // Not tied to a folder on disk: nothing to tell apart.
        let own = self.store.read().ok().and_then(|s| s.clone())?;
        let dirs = own.dirs.as_ref()?;
        let roots = self.roots.read().ok()?.clone();
        if roots.is_empty() {
            return None;
        }
        let store = if roots.iter().any(|r| path_is_within(dir, r)) {
            std::iter::successors(Some(dir.to_path_buf()), |d| parent_of(fs, d))
                .take_while(|d| {
                    roots.iter().any(|r| path_is_within(d, r))
                        && !roots.iter().any(|r| comparable(d) == comparable(r))
                })
                .map(|folder| store_at(dirs, fs, &folder))
                .find(TrustStore::is_decided)?
        } else {
            project_store(dirs, fs, dir)?
        };
        // A worktree of the workspace's repository shares its decision.
        (store.path != own.path).then_some(store)
    }

    /// Note that `what` was refused in the project at `folder` (`None`: the
    /// workspace's), so the user is asked ([`Self::request`]).
    pub fn request_in(&self, folder: Option<&Path>, what: &str) {
        let Some(folder) = folder else {
            return self.request(what);
        };
        let added = self
            .projects()
            .known
            .iter_mut()
            .find(|k| k.folder == folder)
            .filter(|k| {
                k.asks
                    && !k.chosen
                    && !k.put_off
                    && k.level == TrustLevel::Restricted
                    && !k.wanted.iter().any(|w| w == what)
            })
            .map(|k| k.wanted.push(what.to_string()))
            .is_some();
        if added {
            self.changed();
        }
    }

    /// The user's answer about the project at `folder` (`None`, or its own
    /// folder: the workspace's): recorded as that project's decision.
    /// Whether there is such a project.
    pub fn answer(&self, folder: Option<&Path>, level: TrustLevel) -> bool {
        let Some(folder) = self.other(folder) else {
            self.set_level(level);
            return true;
        };
        let store = {
            let projects = self.projects();
            let known = projects.known.iter().find(|k| k.folder == folder);
            known.map(|k| k.store.clone())
        };
        let Some(store) = store else { return false };
        if let Err(e) = store.record(level) {
            tracing::warn!("workspace trust: failed to persist level: {e}");
            return false;
        }
        self.changed();
        true
    }

    /// The user put the question about the project at `folder` off
    /// ([`Self::not_now`]).
    pub fn put_off(&self, folder: Option<&Path>) {
        let Some(folder) = self.other(folder) else {
            return self.not_now();
        };
        for known in &mut self.projects().known {
            if known.folder == folder {
                known.put_off = true;
                known.wanted.clear();
            }
        }
        self.changed();
    }

    /// `folder`, unless it is the workspace's own.
    fn other<'a>(&self, folder: Option<&'a Path>) -> Option<&'a Path> {
        folder.filter(|f| self.folder().as_deref() != Some(*f))
    }

    fn forget_projects(&self) {
        if let Ok(mut projects) = self.projects.lock() {
            let changes = projects.changes;
            *projects = Projects {
                changes,
                ..Default::default()
            };
        }
    }

    fn clear_requests(&self) {
        if let Ok(mut requests) = self.requests.lock() {
            requests.clear();
        }
    }

    fn changed(&self) {
        let observers: Vec<Observer> = match self.observers.lock() {
            Ok(o) => o.clone(),
            Err(_) => return,
        };
        let done: Vec<Observer> = observers.into_iter().filter(|o| !o(self)).collect();
        if !done.is_empty() {
            if let Ok(mut observers) = self.observers.lock() {
                observers.retain(|o| !done.iter().any(|d| Arc::ptr_eq(o, d)));
            }
        }
    }

    /// Update the workspace root after a working-directory change. Only the
    /// containment roots move here; the per-project store is swapped
    /// separately via [`Self::set_store`] (the caller knows the new project's
    /// state directory).
    pub fn set_root(&self, root: Option<PathBuf>) {
        if self.root.read().is_ok_and(|r| *r != root) {
            self.forget_projects();
        }
        if let Ok(mut guard) = self.roots.write() {
            *guard = compute_roots(root.clone());
        }
        if let Ok(mut guard) = self.root.write() {
            *guard = root;
        }
    }

    /// Point persistence at a new project's trust store and adopt that
    /// project's stored level (if any). Called on a working-directory change,
    /// since trust is per-project. Passing `None` detaches persistence.
    pub fn set_store(&self, store: Option<TrustStore>) {
        // Another folder's record: what this one wanted, and its question put
        // off, are not that folder's. The same record again (a window
        // switched back to) keeps them.
        let same = match (self.store.read().ok().as_deref(), &store) {
            (Some(Some(old)), Some(new)) => old.path == new.path,
            _ => false,
        };
        if !same {
            self.not_now.store(false, Ordering::Relaxed);
            self.clear_requests();
            self.forget_projects();
        }
        if let Some(store) = &store {
            // Adopt the new project's level (the safe default when it has no
            // recorded decision) — never inherit the previous project's level.
            self.store_level(store.level());
            self.chosen.store(store.is_chosen(), Ordering::Relaxed);
        }
        if let Ok(mut guard) = self.store.write() {
            *guard = store;
        }
        self.changed();
    }

    /// Make `level` the user's default for undecided folders in this handle
    /// too, as their config now says: a level recorded for the folder stays.
    ///
    /// [`Self::save_default`] saves it first.
    pub fn set_default(&self, level: TrustLevel) {
        {
            let Ok(mut store) = self.store.write() else {
                return;
            };
            let Some(store) = store.as_mut() else { return };
            store.default = Some(level);
            self.store_level(store.level());
            self.chosen.store(true, Ordering::Relaxed);
        }
        for known in &mut self.projects().known {
            known.store.default = Some(level);
        }
        DECISIONS.fetch_add(1, Ordering::Relaxed);
        self.clear_requests();
        self.changed();
    }

    /// Decide whether spawning `command` (with the child's `cwd`) may proceed.
    /// Without its arguments: see [`Self::decide_with`].
    pub fn decide(&self, command: &str, cwd: Option<&str>) -> SpawnDecision {
        self.decide_with(command, &[], cwd)
    }

    /// Decide whether running `command` with `args` (in the child's `cwd`)
    /// may proceed: by the trust of the project it works in. The arguments
    /// matter for git, which can be pointed at a repository other than its
    /// folder (`-C`, `--git-dir`, `--work-tree`).
    pub fn decide_with(&self, command: &str, args: &[String], cwd: Option<&str>) -> SpawnDecision {
        if self.level() == TrustLevel::Blocked {
            return SpawnDecision::Deny(
                "workspace trust is set to Blocked — no processes may run".to_string(),
            );
        }
        let roots = self.roots.read().map(|r| r.clone()).unwrap_or_default();
        let dir = match (cwd, roots.first()) {
            (Some(c), _) if Path::new(c).is_absolute() => Some(PathBuf::from(c)),
            (Some(c), Some(base)) => Some(base.join(c)),
            (None, Some(base)) => Some(base.clone()),
            _ => None,
        };
        let git = is_git(command).then(|| git_pointed_at(dir.as_deref(), args));
        let dirs: Vec<PathBuf> = match &git {
            Some(git) => git.dirs.clone(),
            None => dir.clone().into_iter().collect(),
        };
        // The projects it works in, each once; the workspace's when in none.
        let mut projects: Vec<FilesTrust> = Vec::new();
        for trust in dirs.iter().map(|d| self.of_known(d)) {
            if !projects.iter().any(|p| p.other == trust.other) {
                projects.push(trust);
            }
        }
        if projects.is_empty() {
            projects.push(self.own_trust());
        }
        // A program out of the workspace's own files is its, wherever it runs.
        if git.is_none() && projects.iter().all(|p| p.other.is_some()) {
            projects.push(self.own_trust());
        }
        for project in projects {
            let reason = match project.level {
                TrustLevel::Trusted => continue,
                TrustLevel::Blocked => Some(
                    "this project's trust is set to Blocked — no processes may run in it"
                        .to_string(),
                ),
                TrustLevel::Restricted => match &git {
                    Some(git) => self.git_refused(git, &dirs),
                    None => {
                        let mut theirs =
                            compute_roots(project.other.clone().or_else(|| self.folder()));
                        if project.other.is_none() {
                            theirs.extend(roots.iter().cloned());
                        }
                        self.refused_from(&theirs, command, dir.as_deref())
                    }
                },
            };
            if let Some(reason) = reason {
                self.request_in(project.other.as_deref(), program_name(command));
                return SpawnDecision::Deny(reason);
            }
        }
        SpawnDecision::Allow
    }

    /// Why git may not run in a project that isn't trusted, if so.
    ///
    /// git reads the configuration of the repository it runs in, and that
    /// names programs git runs: `core.fsmonitor` and the hooks on `git
    /// status`, filter drivers on `git status` and `git diff`, textconv on
    /// `git blame`, `gpg.program` on `git log`. A repository is the project's
    /// own code, so git runs in one only once it is trusted. A folder outside
    /// any repository gives git nothing of the project's to run.
    fn git_refused(&self, git: &GitPointed, dirs: &[PathBuf]) -> Option<String> {
        // On another machine, this disk says nothing about whether git finds
        // a repository there; and git pointed elsewhere (`-C`, `--git-dir`,
        // `--work-tree`) runs that repository's config.
        (self.is_remote() || git.explicit_repository || dirs.iter().any(|d| in_git_repository(d)))
            .then(|| {
                "workspace trust is Restricted — git runs programs the repository's \
                 configuration names; trust this folder to run git in it"
                    .to_string()
            })
    }

    /// Why `command` may not run where only programs from elsewhere than
    /// `roots` may, if so: it is a path into them.
    ///
    /// A bare command name (no path separator) is resolved by the OS via
    /// `$PATH`. Under Restricted no env is activated, so the repo's `bin/` is
    /// never on `$PATH` and a bare name resolves to a system/user tool: only
    /// explicit paths can be judged for containment.
    fn refused_from(&self, roots: &[PathBuf], command: &str, dir: Option<&Path>) -> Option<String> {
        if !looks_like_path(command) {
            return None;
        }
        let base = dir.or(roots.first().map(PathBuf::as_path))?;
        let candidate = lexical_normalize(&base.join(command));
        roots
            .iter()
            .any(|r| path_is_within(&candidate, r))
            .then(|| {
                format!(
                    "workspace trust is Restricted — refusing to run '{command}' \
                     from inside the project; trust this folder to allow it"
                )
            })
    }
}

/// Build the list of normalized roots (given + canonical) to check against.
fn compute_roots(root: Option<PathBuf>) -> Vec<PathBuf> {
    let Some(root) = root else {
        return Vec::new();
    };
    let mut roots = vec![lexical_normalize(&root)];
    if let Ok(canonical) = crate::model::filesystem::canonical_path(&root) {
        let canonical = lexical_normalize(&canonical);
        if !roots.contains(&canonical) {
            roots.push(canonical);
        }
    }
    roots
}

/// Whether `command` names a path (vs. a bare name resolved via `$PATH`).
fn looks_like_path(command: &str) -> bool {
    command.contains('/') || command.contains('\\')
}

/// The program's file name: what the trust prompt says wants to run.
fn program_name(command: &str) -> &str {
    command
        .rsplit(['/', '\\'])
        .next()
        .filter(|n| !n.is_empty())
        .unwrap_or(command)
}

/// Whether `command` runs git: `git`, a path to it, `git.exe` (any case).
fn is_git(command: &str) -> bool {
    let name = program_name(command);
    let name = name
        .get(name.len().saturating_sub(4)..)
        .filter(|ext| ext.eq_ignore_ascii_case(".exe"))
        .map_or(name, |_| &name[..name.len() - 4]);
    name.eq_ignore_ascii_case("git")
}

/// Where git works, going by its options before its subcommand: the folder it
/// runs in (`dir`, moved by each `-C`), then the repository named outright
/// (`--git-dir`, `--work-tree`, which need no `.git` above the folder to find
/// one).
struct GitPointed {
    dirs: Vec<PathBuf>,
    explicit_repository: bool,
}

fn git_pointed_at(dir: Option<&Path>, args: &[String]) -> GitPointed {
    let mut at = dir.map(Path::to_path_buf);
    let mut named: Vec<PathBuf> = Vec::new();
    let from = |base: &Option<PathBuf>, path: &str| match base {
        Some(base) => base.join(path),
        None => PathBuf::from(path),
    };
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        let arg = arg.as_str();
        if arg == "-C" {
            let Some(next) = args.next() else { break };
            at = Some(from(&at, next));
        } else if arg == "--git-dir" || arg == "--work-tree" {
            named.extend(args.next().map(|path| from(&at, path)));
        } else if let Some(path) = arg
            .strip_prefix("--git-dir=")
            .or_else(|| arg.strip_prefix("--work-tree="))
        {
            named.push(from(&at, path));
        } else if matches!(
            arg,
            "-c" | "--namespace" | "--config-env" | "--attr-source" | "--super-prefix"
        ) {
            // An option that takes the next argument as its value.
            args.next();
        } else if !arg.starts_with('-') {
            // The subcommand: what follows is its own.
            break;
        }
    }
    GitPointed {
        explicit_repository: !named.is_empty(),
        dirs: at.into_iter().chain(named).collect(),
    }
}

/// Whether git, run in `dir`, would find a repository: `dir` or a folder
/// above it holds `.git` (a directory, or the file a worktree or submodule
/// has). A `dir` that can't be read here (a remote host's path, a folder
/// not made yet) counts as one: whether git finds a repository there can't
/// be told, so it waits for trust like one.
fn in_git_repository(dir: &Path) -> bool {
    if std::fs::metadata(dir).is_err() {
        return true;
    }
    dir.ancestors()
        .any(|d| std::fs::symlink_metadata(d.join(".git")).is_ok())
}

/// Lexically resolve `.`/`..` without touching the filesystem (so it never
/// fails or blocks, and works on paths that don't exist yet).
fn lexical_normalize(p: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for comp in p.components() {
        match comp {
            Component::CurDir => {}
            Component::ParentDir => {
                // Pop a real directory component; otherwise keep the `..`
                // (e.g. a leading `..` with nothing above it to cancel).
                if out.file_name().is_some() {
                    out.pop();
                } else {
                    out.push("..");
                }
            }
            other => out.push(other.as_os_str()),
        }
    }
    out
}

/// Whether `candidate` is at or under `root` (both already normalized).
fn path_is_within(candidate: &Path, root: &Path) -> bool {
    let (candidate, root) = (comparable(candidate), comparable(root));
    candidate == root || candidate.starts_with(&root)
}

/// `p` spelled as Windows matches it: one path has many spellings there,
/// `\\?\C:\proj` and `C:\proj`, `c:\PROJ` and `C:/proj`, and every one
/// of them names the same folder. A program named by one spelling is still
/// inside a project whose root was kept in another.
#[cfg(windows)]
fn comparable(p: &Path) -> PathBuf {
    let s = p.to_string_lossy().replace('/', "\\");
    let key = match s.strip_prefix(r"\\?\UNC\") {
        Some(share) => format!(r"\\{share}"),
        None => s.strip_prefix(r"\\?\").unwrap_or(&s).to_string(),
    };
    PathBuf::from(key.to_lowercase())
}

/// `p` as it is: elsewhere a path has one spelling once normalized.
#[cfg(not(windows))]
fn comparable(p: &Path) -> PathBuf {
    p.to_path_buf()
}

/// Serialized form of one project's trust decision. A struct (rather than a
/// bare enum) leaves room to record more per-decision metadata later without
/// breaking the file format.
#[derive(Debug, serde::Serialize, serde::Deserialize)]
struct StoredTrust {
    level: TrustLevel,
    /// Picked by Fresh, not by a person: older versions trusted a folder with
    /// no project files without asking. Read so such a record counts as no
    /// decision; never written.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    automatic: bool,
}

/// On-disk persistence of *one* project's trust decision: a small JSON file
/// (`trust.json`) inside that project's state directory
/// (`<data_dir>/workspaces/<encoded-path>/`).
///
/// One file per project — not a shared map — so concurrent `fresh` processes
/// on different projects never contend over the same file. Trust is a
/// per-user security decision and lives in the user's data dir, never inside
/// the repository (a repo must not be able to vouch for itself).
#[derive(Debug, Clone)]
pub struct TrustStore {
    path: PathBuf,
    /// The folder the decision is about.
    folder: Option<PathBuf>,
    /// The level the user's config gives folders they made no decision for
    /// (`workspace_trust.default_level`); `None` asks. Never written to
    /// `path`, so changing the setting changes every such folder.
    default: Option<TrustLevel>,
    /// Where every folder's decision is kept, to look up other projects'
    /// than this one ([`WorkspaceTrust::of`]).
    dirs: Option<crate::config_io::DirectoryContext>,
}

/// Counts the decisions made in this process, so that what was worked out
/// from earlier ones is worked out again.
static DECISIONS: AtomicU64 = AtomicU64::new(0);

/// See [`DECISIONS`].
fn decisions_made() -> u64 {
    DECISIONS.load(Ordering::Relaxed)
}

/// The trust of the project some files are in, for what a program started on
/// those files would load.
#[derive(Debug, Clone)]
pub struct FilesTrust {
    pub level: TrustLevel,
    /// Whether the user still has to be asked: `level` is only the stand-in.
    pub undecided: bool,
    /// The project's folder, when it isn't the workspace's trust.
    pub other: Option<PathBuf>,
}

impl TrustStore {
    /// Trust file for the project whose state lives in `project_state_dir`
    /// (see `DirectoryContext::project_state_dir`).
    pub fn for_project_dir(project_state_dir: &Path) -> Self {
        Self {
            path: project_state_dir.join("trust.json"),
            folder: None,
            default: None,
            dirs: None,
        }
    }

    /// This project's trust level. Always concrete: a project that has never
    /// been decided reads as the user's default level, else `Restricted` — there is no
    /// "undecided" trust *value*. Whether a decision has actually been recorded
    /// (and thus whether to prompt) is a separate question, see [`Self::is_decided`].
    pub fn level(&self) -> TrustLevel {
        self.recorded_level().or(self.default).unwrap_or_default()
    }

    /// Whether this project has a recorded trust decision on disk. Drives the
    /// open-time prompt: undecided projects are prompted, decided ones are not.
    pub fn is_decided(&self) -> bool {
        self.recorded_level().is_some()
    }

    /// Whether the level is one a person chose, for this project or as their
    /// default: undecided projects are asked about, others are not. Every
    /// decision on record is a person's (see [`Self::recorded`]).
    pub fn is_chosen(&self) -> bool {
        self.is_decided() || self.default.is_some()
    }

    /// The raw recorded level, or `None` if no valid decision is on disk. A
    /// corrupt file reads as `None` (treated as undecided; the next write
    /// rewrites it cleanly) rather than crashing. Private: callers want either
    /// a concrete [`Self::level`] or the [`Self::is_decided`] predicate.
    fn recorded_level(&self) -> Option<TrustLevel> {
        self.recorded().map(|s| s.level)
    }

    /// The decision on record. One Fresh once made by itself (it trusted a
    /// folder with no project files without asking) is not a decision: the
    /// folder may have gained project files since, so it is asked about like
    /// any undecided folder.
    fn recorded(&self) -> Option<StoredTrust> {
        let text = std::fs::read_to_string(&self.path).ok()?;
        serde_json::from_str::<StoredTrust>(&text)
            .ok()
            .filter(|s| !s.automatic)
    }

    /// Record `level` for this project, written atomically (a pid-tagged temp
    /// file, then rename, so a half-written file is never observed and two
    /// processes don't clobber each other's temp).
    pub fn record(&self, level: TrustLevel) -> io::Result<()> {
        self.write(level)
    }

    fn write(&self, level: TrustLevel) -> io::Result<()> {
        if let Some(parent) = self.path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        let json = serde_json::to_string_pretty(&StoredTrust {
            level,
            automatic: false,
        })
        .map_err(io::Error::other)?;
        let tmp = self
            .path
            .with_extension(format!("json.{}.tmp", std::process::id()));
        std::fs::write(&tmp, json.as_bytes())?;
        std::fs::rename(&tmp, &self.path)?;
        DECISIONS.fetch_add(1, Ordering::Relaxed);
        Ok(())
    }
}

/// The folder whose recorded decision governs `root`.
///
/// For a **linked git worktree** that is the repo's *main* worktree, not the
/// checkout: `git worktree add` produces a second working copy of the same
/// repository, with the same manifests, the same build scripts and the same
/// language servers. Asking the trust question again per worktree asks the
/// user the same question about the same code, and an agent-per-worktree
/// workflow (the Orchestrator's whole point) turns that into a prompt on every
/// new session. One repo, one decision.
///
/// Everything else — the main worktree, a plain directory, a submodule —
/// answers with `root` itself, so the mapping is identity for every workspace
/// that isn't a linked worktree.
///
/// Detection is the same one git uses and needs no subprocess: a linked
/// worktree's `.git` is a *file* holding `gitdir: <per-worktree git dir>`, and
/// that dir holds a `commondir` file pointing at the shared `.git`. The main
/// worktree's root is that shared dir's parent. A submodule also has a `.git`
/// file but its git dir has **no** `commondir`, so it falls through to
/// identity rather than being wrongly folded into the superproject (guideline
/// 9: recover on the specific shape, not on any `.git` file).
///
/// Reads route through `fs` so an SSH/container workspace resolves against the
/// host that actually holds the repo.
pub fn trust_owner_root(fs: &dyn crate::model::filesystem::FileSystem, root: &Path) -> PathBuf {
    linked_worktree_main_root(fs, root).unwrap_or_else(|| root.to_path_buf())
}

/// The trust store that governs `root`: that of the project it is in, the
/// git repository around it, else the nearest folder with project files,
/// else `root` itself; or of a folder on the way there, when the user decided
/// about that one. The single place a workspace root becomes a `trust.json`
/// path: every caller that anchors trust goes through here, so that neither
/// that nor worktrees ([`trust_owner_root`]) can be forgotten at one of them.
///
/// Note this deliberately does *not* apply to the project's **env** store:
/// a worktree is a separate checkout that may carry its own `.venv`, so env
/// recipes stay keyed on the workspace's own directory.
pub fn store_for_workspace(
    dir_context: &crate::config_io::DirectoryContext,
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) -> TrustStore {
    project_store(dir_context, fs, root).unwrap_or_else(|| store_at(dir_context, fs, root))
}

/// Save `level` as the user's for every folder without a decision of its own
/// (`workspace_trust.default_level`), in their own config: a project's is not
/// read for it. `None`: it could not be saved.
pub fn save_default_level(
    dir_context: &crate::config_io::DirectoryContext,
    root: &Path,
    level: TrustLevel,
) -> Option<DefaultTrustLevel> {
    use crate::config_io::{ConfigLayer, ConfigResolver};
    let default = match level {
        TrustLevel::Trusted => DefaultTrustLevel::Trusted,
        TrustLevel::Restricted => DefaultTrustLevel::Restricted,
        TrustLevel::Blocked => DefaultTrustLevel::Blocked,
    };
    let changes = HashMap::from([(
        "/workspace_trust/default_level".to_string(),
        serde_json::json!(level.as_str()),
    )]);
    let saved = ConfigResolver::new(dir_context.clone(), root.to_path_buf()).save_changes_to_layer(
        &changes,
        &Default::default(),
        ConfigLayer::User,
    );
    if let Err(e) = saved {
        tracing::error!("Failed to save the default trust level: {e}");
        return None;
    }
    (ConfigResolver::default_trust_level(dir_context) == default).then_some(default)
}

/// The trust store of the project around `dir`, if it is in one.
fn project_store(
    dir_context: &crate::config_io::DirectoryContext,
    fs: &dyn crate::model::filesystem::FileSystem,
    dir: &Path,
) -> Option<TrustStore> {
    let mut last = None;
    for folder in project_folders(fs, dir) {
        let store = store_at(dir_context, fs, &folder);
        if store.is_decided() {
            return Some(store);
        }
        last = Some(store);
    }
    last
}

/// The trust store of `folder` itself (a linked worktree's: its
/// repository's).
fn store_at(
    dir_context: &crate::config_io::DirectoryContext,
    fs: &dyn crate::model::filesystem::FileSystem,
    folder: &Path,
) -> TrustStore {
    let mut store =
        TrustStore::for_project_dir(&trust_state_dir(&dir_context.data_dir, fs, folder));
    store.folder = Some(folder.to_path_buf());
    store.default = match crate::config_io::ConfigResolver::default_trust_level(dir_context) {
        DefaultTrustLevel::Ask => None,
        DefaultTrustLevel::Trusted => Some(TrustLevel::Trusted),
        DefaultTrustLevel::Restricted => Some(TrustLevel::Restricted),
        DefaultTrustLevel::Blocked => Some(TrustLevel::Blocked),
    };
    store.dirs = Some(dir_context.clone());
    store
}

/// Where the decision for the folder at `root`, read through `fs`, is kept
/// in the data directory `data_dir`: its repository's (a linked worktree's
/// is its main worktree's), on the machine `fs` is of
/// ([`FileSystem::trust_place`]). A folder on an SSH host has a record of
/// its own, never the one of the folder at the same path here.
///
/// [`FileSystem::trust_place`]: crate::model::filesystem::FileSystem::trust_place
pub fn trust_state_dir(
    data_dir: &Path,
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) -> PathBuf {
    crate::config_io::DirectoryContext::project_state_dir_at(
        data_dir,
        fs.trust_place(),
        &trust_owner_root(fs, root),
    )
}

/// Point `trust` at the folder at `root`, read through `fs`, and adopt the
/// decision that governs it ([`store_for_workspace`]): for a trust made
/// before its folder was known (a remote connection, which reaches the host
/// first and finds the folder there).
pub fn anchor(
    trust: &WorkspaceTrust,
    dir_context: &crate::config_io::DirectoryContext,
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) {
    anchor_to(trust, fs, root, store_for_workspace(dir_context, fs, root));
}

/// [`anchor`], with the decision kept in `store`.
pub fn anchor_to(
    trust: &WorkspaceTrust,
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
    store: TrustStore,
) {
    trust.set_root(Some(root.to_path_buf()));
    trust.set_remote(fs.trust_place().is_some());
    trust.set_store(Some(store));
}

fn parent_of(fs: &dyn crate::model::filesystem::FileSystem, dir: &Path) -> Option<PathBuf> {
    fs.at(dir.as_host())
        .parent()
        .map(|p| p.as_path().to_path_buf())
}

/// The folders from `dir` up to that of the project it is in, the nearest
/// first: the git repository around it, else the nearest folder with project
/// files. Empty when it is in none. The home folder and those above it are
/// nobody's project: a `~/package.json`, or dotfiles kept in `~/.git`, must
/// not make one decision cover everything the user downloads.
fn project_folders(fs: &dyn crate::model::filesystem::FileSystem, dir: &Path) -> Vec<PathBuf> {
    let mut homes = Vec::new();
    if let Ok(home) = fs.home_dir() {
        homes.extend(fs.canonicalize(home.as_host_path()));
        homes.push(home);
    }
    let mut folders: Vec<PathBuf> =
        std::iter::successors(Some(dir.to_path_buf()), |d| parent_of(fs, d))
            .take_while(|d| {
                parent_of(fs, d).is_some() && !homes.iter().any(|h| h.as_path().starts_with(d))
            })
            .collect();
    let has_git = |d: &PathBuf| {
        fs.exists(
            fs.at(d.as_host())
                .join_name(std::ffi::OsStr::new(".git"))
                .as_host_path(),
        )
    };
    let top = folders.iter().position(has_git).or_else(|| {
        folders
            .iter()
            .position(|d| !executable_content_markers(fs, d).is_empty())
    });
    folders.truncate(top.map_or(0, |t| t + 1));
    folders
}

/// Resolve `root` to the main worktree of the repository it belongs to, or
/// `None` when `root` is not a linked worktree. See [`trust_owner_root`].
fn linked_worktree_main_root(
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) -> Option<PathBuf> {
    // `.git` as a regular file (rather than a directory) is the marker of a
    // worktree or submodule checkout. `read_file` on a directory errors, so
    // this doubles as the file/dir test without a second round-trip.
    let text = String::from_utf8(
        fs.read_file(
            fs.at(root.as_host())
                .join_name(std::ffi::OsStr::new(".git"))
                .as_host_path(),
        )
        .ok()?,
    )
    .ok()?;
    let git_dir = resolve_git_pointer(fs, root, text.trim().strip_prefix("gitdir:")?.trim());
    // Only a *linked worktree* git dir carries `commondir`; a submodule's does
    // not, and the main worktree never reaches here (its `.git` is a dir).
    let common = String::from_utf8(
        fs.read_file(
            fs.at(git_dir.as_host())
                .join_name(std::ffi::OsStr::new("commondir"))
                .as_host_path(),
        )
        .ok()?,
    )
    .ok()?;
    let common_dir = resolve_git_pointer(fs, &git_dir, common.trim());
    // The shared git dir is `<main worktree>/.git`; its parent is the root —
    // split by the filesystem that holds it, since every read above went
    // through it too.
    let main_root = fs
        .at(fs.at(common_dir.as_host()).parent()?)
        .normalize()
        .into_path_buf();
    // A degenerate pointer that resolves back to this checkout is identity —
    // report `None` so the caller keeps `root` untouched.
    let here = fs.at(root.as_host()).normalize().into_path_buf();
    (main_root != here).then_some(main_root)
}

/// Resolve a git pointer path (the target of a `.git` file or of a
/// `commondir`), which git writes either absolute or relative to `base`.
///
/// Under `fs`'s rules: the repository is on that filesystem, so whether the
/// pointer is already rooted, and how it joins onto `base`, are its
/// questions. `std::path` answered for the client, which on a Windows client
/// read a POSIX `gitdir:` pointer as relative and joined it with a backslash.
fn resolve_git_pointer(
    fs: &dyn crate::model::filesystem::FileSystem,
    base: &Path,
    target: &str,
) -> PathBuf {
    let at = fs.at(Path::new(target).as_host());
    let joined = if at.is_absolute() {
        at.path().to_host_path_buf()
    } else {
        fs.at(base.as_host()).join_rel(target)
    };
    fs.at(joined.as_host_path()).normalize().into_path_buf()
}

/// Whether a workspace contains content whose execution trust matters — i.e.
/// whether opening it should prompt for a trust decision. Detection is
/// **passive** (a shallow scan of the root for marker files/dirs); it never
/// runs anything.
///
/// This covers both env-manager files *and* project manifests, because a
/// recognized project is one whose language server will auto-start — and that
/// load runs project-controlled code (analyzers, build scripts, proc-macros),
/// which is gated on trust (see `LspManager`). So prompting for a recognized
/// project is what lets the user enable its tooling. A folder with none of
/// these is plain text/docs — nothing to gate, no prompt.
pub fn workspace_has_executable_content(
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) -> bool {
    !executable_content_markers(fs, root).is_empty()
}

/// The specific marker files/dirs in `root` that make it "executable content"
/// (see [`workspace_has_executable_content`]). Returned so the trust prompt can
/// tell the user *why* it appeared (e.g. ".envrc, .venv, App.sln"). Shallow,
/// passive scan — never runs anything. Order is roughly env-managers, then
/// repo-local toolchains, then devcontainer, then .NET project files.
pub fn executable_content_markers(
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
) -> Vec<String> {
    let mut found = Vec::new();

    // One listing per folder rather than one question per marker: every folder
    // above a file can be looked at, and a remote answers each separately.
    let listed = fs.read_dir(root.as_host()).ok();
    let named = |name: &str| listed.iter().flatten().find(|e| e.name == name);
    let exists = |m: &str| match &listed {
        Some(_) => named(m).is_some(),
        None => fs.exists(fs.at(root.as_host()).join_rel(m).as_host_path()),
    };
    let is_file = |m: &str| match &listed {
        Some(_) => {
            named(m).is_some_and(|e| e.entry_type != crate::model::filesystem::EntryType::Directory)
        }
        None => fs
            .is_file(fs.at(root.as_host()).join_rel(m).as_host_path())
            .unwrap_or(false),
    };

    // Env-manager markers come from the single built-in detector list
    // (`config::default_env_detectors`), so the trust prompt and env
    // activation can never disagree about what an env file is. We check
    // existence only (file *or* dir) and ignore each detector's `require`
    // evidence: for trust, the mere presence of `.venv`/`.envrc`/`Pipfile`/…
    // is the signal; whether the env is actually *activatable* is the
    // activation path's concern (`detect_env`), not trust's.
    for d in crate::config::default_env_detectors() {
        for m in &d.markers {
            if exists(m) {
                found.push(m.clone());
            }
        }
    }

    // Project manifests whose language servers run project code at load.
    const FILE_MARKERS: &[&str] = &[
        "Cargo.toml",            // rust-analyzer: build scripts, proc-macros
        "go.mod",                // gopls
        "package.json",          // ts/eslint, npm scripts
        "pyproject.toml",        // python tooling
        "pom.xml",               // jdtls / maven
        "build.gradle",          // jdtls / gradle
        "build.gradle.kts",      // gradle (kotlin dsl)
        "CMakeLists.txt",        // clangd (compile_commands generation)
        "compile_commands.json", // clangd
        "Gemfile",               // ruby
        "composer.json",         // php
    ];
    for m in FILE_MARKERS {
        if is_file(m) {
            found.push((*m).to_string());
        }
    }
    // Dev container: reopening / building it runs code.
    if (exists(".devcontainer")
        && fs
            .is_file(
                fs.at(root.as_host())
                    .join_rel(".devcontainer/devcontainer.json")
                    .as_host_path(),
            )
            .unwrap_or(false))
        || is_file(".devcontainer.json")
    {
        found.push("devcontainer.json".to_string());
    }
    // C# / .NET: loading a project runs restore/build and design-time
    // analyzers/source-generators, so a solution or project file at the root
    // is executable content. Report the actual file name(s).
    for entry in listed.iter().flatten() {
        if let Some(ext) = fs.at(&entry.path).extension().and_then(|s| s.to_str()) {
            if matches!(ext, "sln" | "csproj" | "fsproj") {
                found.push(entry.name.clone());
            }
        }
    }
    found
}

/// The activatable environment detected at a workspace root. Serializes to
/// `{ "name", "kind", "snippet" }` (kind as `"path-only"` / `"shell"`), which
/// is what the env-manager plugin reads via `editor.detectedEnv()`.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
pub struct DetectedEnv {
    /// Status-pill label (the matching detector's `name`).
    pub name: String,
    /// Activation risk class.
    pub kind: crate::config::EnvKind,
    /// Ready-to-run activation snippet (`{dir}` already expanded to `root`).
    pub snippet: String,
}

/// Detect the activatable environment at `root` using `detectors`
/// (first match wins). The single activation-detection entry point: the
/// env-manager plugin consumes this result and never probes the filesystem
/// itself, and core surfaces it through the plugin state snapshot.
///
/// A detector matches when any of its `markers` exists *and* — if it lists
/// `require` evidence — at least one required path also exists (e.g. a `.venv`
/// directory that actually contains an interpreter). The returned snippet has
/// `{dir}` expanded to `root`.
pub fn detect_env(
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
    detectors: &[crate::config::EnvDetector],
) -> Option<DetectedEnv> {
    probe_env(fs, root, detectors).0
}

/// [`detect_env`], plus whether a detector's marker was found without its
/// `require` evidence: a venv still being written can finish inside the
/// marker directory, where a watch on the root does not see it.
pub fn probe_env(
    fs: &dyn crate::model::filesystem::FileSystem,
    root: &Path,
    detectors: &[crate::config::EnvDetector],
) -> (Option<DetectedEnv>, bool) {
    let mut incomplete = false;
    for d in detectors {
        if !d
            .markers
            .iter()
            .any(|m| fs.exists(fs.at(root.as_host()).join_rel(m).as_host_path()))
        {
            continue;
        }
        if !d.require.is_empty()
            && !d
                .require
                .iter()
                .any(|r| fs.exists(fs.at(root.as_host()).join_rel(r).as_host_path()))
        {
            incomplete = true;
            continue;
        }
        let env = DetectedEnv {
            name: d.name.clone(),
            kind: d.kind,
            snippet: d.snippet.replace("{dir}", &root.to_string_lossy()),
        };
        return (Some(env), incomplete);
    }
    (None, incomplete)
}

/// Map a trust decision for `command` (with the child's `cwd`) onto a spawn
/// result: `Ok(())` to proceed, or an `Err` carrying the deny reason. The
/// shared one-liner every spawner impl calls at the top of each spawn method,
/// so the Allow/Deny→error policy lives in exactly one place even though the
/// *check site* is per-backend.
pub fn gate(
    trust: &WorkspaceTrust,
    command: &str,
    args: &[String],
    cwd: Option<&str>,
) -> Result<(), SpawnError> {
    match trust.decide_with(command, args, cwd) {
        SpawnDecision::Allow => Ok(()),
        SpawnDecision::Deny(reason) => Err(SpawnError::Process(reason)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn trust(root: &str, level: TrustLevel) -> WorkspaceTrust {
        WorkspaceTrust::new(Some(PathBuf::from(root)), level)
    }

    #[test]
    fn trusted_allows_everything() {
        let t = trust("/home/u/proj", TrustLevel::Trusted);
        assert_eq!(
            t.decide("/home/u/proj/.venv/bin/python", None),
            SpawnDecision::Allow
        );
        assert_eq!(t.decide("rg", None), SpawnDecision::Allow);
    }

    #[test]
    fn blocked_denies_everything() {
        let t = trust("/home/u/proj", TrustLevel::Blocked);
        assert!(matches!(t.decide("rg", None), SpawnDecision::Deny(_)));
        assert!(matches!(
            t.decide("/usr/bin/git", None),
            SpawnDecision::Deny(_)
        ));
    }

    #[test]
    fn restricted_allows_bare_command_names() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        // System/user tools resolved via $PATH are fine.
        assert_eq!(t.decide("rg", Some("/home/u/proj")), SpawnDecision::Allow);
        assert_eq!(t.decide("python3", None), SpawnDecision::Allow);
    }

    #[test]
    fn restricted_blocks_absolute_path_inside_workspace() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        assert!(matches!(
            t.decide("/home/u/proj/.venv/bin/python", None),
            SpawnDecision::Deny(_)
        ));
    }

    #[test]
    fn restricted_allows_absolute_path_outside_workspace() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        assert_eq!(t.decide("/usr/bin/python3", None), SpawnDecision::Allow);
    }

    #[test]
    fn restricted_blocks_relative_path_resolving_into_workspace() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        // `./.venv/bin/python` from the project cwd.
        assert!(matches!(
            t.decide("./.venv/bin/python", Some("/home/u/proj")),
            SpawnDecision::Deny(_)
        ));
        // A nested cwd still resolves inside.
        assert!(matches!(
            t.decide("../.venv/bin/python", Some("/home/u/proj/src")),
            SpawnDecision::Deny(_)
        ));
    }

    #[test]
    fn restricted_allows_relative_path_escaping_workspace() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        // `../evil` from the project root lands outside the workspace.
        assert_eq!(
            t.decide("../evil", Some("/home/u/proj")),
            SpawnDecision::Allow
        );
    }

    #[test]
    fn restricted_does_not_confuse_sibling_prefix() {
        // `/home/u/proj-evil` must not count as inside `/home/u/proj`.
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        assert_eq!(
            t.decide("/home/u/proj-evil/bin/x", None),
            SpawnDecision::Allow
        );
    }

    #[test]
    fn restricted_without_root_allows() {
        let t = WorkspaceTrust::new(None, TrustLevel::Restricted);
        assert_eq!(t.decide("/anything/at/all", None), SpawnDecision::Allow);
    }

    /// Windows spells one path many ways; a project program is refused in
    /// every spelling, and a folder whose name only starts like the
    /// project's is still outside it.
    #[cfg(windows)]
    #[test]
    fn restricted_refuses_a_project_program_however_windows_spells_it() {
        let t = trust(r"C:\Users\u\proj", TrustLevel::Restricted);
        for cmd in [
            r"\\?\C:\Users\u\proj\tool.cmd",
            r"c:\users\U\PROJ\tool.cmd",
            "C:/Users/u/proj/tool.cmd",
        ] {
            assert!(
                matches!(t.decide(cmd, None), SpawnDecision::Deny(_)),
                "{cmd}"
            );
        }
        assert_eq!(
            t.decide(r"\\?\C:\Users\u\proj-evil\tool.cmd", None),
            SpawnDecision::Allow
        );
    }

    #[test]
    fn set_level_takes_effect_immediately() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        let cmd = "/home/u/proj/.venv/bin/python";
        assert!(matches!(t.decide(cmd, None), SpawnDecision::Deny(_)));
        t.set_level(TrustLevel::Trusted);
        assert_eq!(t.decide(cmd, None), SpawnDecision::Allow);
        t.set_level(TrustLevel::Blocked);
        assert!(matches!(t.decide("rg", None), SpawnDecision::Deny(_)));
    }

    #[test]
    fn set_root_updates_containment() {
        let t = trust("/home/u/proj", TrustLevel::Restricted);
        let cmd = "/home/u/other/.venv/bin/python";
        assert_eq!(t.decide(cmd, None), SpawnDecision::Allow);
        t.set_root(Some(PathBuf::from("/home/u/other")));
        assert!(matches!(t.decide(cmd, None), SpawnDecision::Deny(_)));
    }

    #[test]
    fn level_round_trips_through_u8() {
        for lvl in [
            TrustLevel::Restricted,
            TrustLevel::Trusted,
            TrustLevel::Blocked,
        ] {
            assert_eq!(TrustLevel::from_u8(lvl.as_u8()), lvl);
        }
        // Unknown byte falls back to the safe default.
        assert_eq!(TrustLevel::from_u8(99), TrustLevel::Restricted);
    }

    #[test]
    fn lexical_normalize_resolves_dot_segments() {
        assert_eq!(
            lexical_normalize(Path::new("/a/b/../c/./d")),
            PathBuf::from("/a/c/d")
        );
    }

    #[test]
    fn store_round_trips_level_for_one_project() {
        let tmp = tempfile::tempdir().unwrap();
        let proj_dir = tmp.path().join("a/b/proj");
        let store = TrustStore::for_project_dir(&proj_dir);

        // Undecided reads as the safe default, not as a missing value.
        assert!(!store.is_decided());
        assert_eq!(store.level(), TrustLevel::default());
        store.record(TrustLevel::Trusted).unwrap();
        assert!(store.is_decided());
        assert_eq!(store.level(), TrustLevel::Trusted);
        // Overwrite wins.
        store.record(TrustLevel::Blocked).unwrap();
        assert_eq!(store.level(), TrustLevel::Blocked);
        // The file lives inside the project's own state directory.
        assert!(proj_dir.join("trust.json").exists());
    }

    #[test]
    fn separate_projects_use_separate_files() {
        let tmp = tempfile::tempdir().unwrap();
        let a = TrustStore::for_project_dir(&tmp.path().join("a"));
        let b = TrustStore::for_project_dir(&tmp.path().join("b"));
        a.record(TrustLevel::Trusted).unwrap();
        // b is untouched by a's write — no shared file.
        assert_eq!(a.level(), TrustLevel::Trusted);
        assert!(a.is_decided());
        assert!(!b.is_decided());
        assert_eq!(b.level(), TrustLevel::default());
    }

    #[test]
    fn set_level_persists_through_store() {
        let tmp = tempfile::tempdir().unwrap();
        let proj_dir = tmp.path().join("proj");
        let wt = WorkspaceTrust::new_persistent(
            Some(proj_dir.clone()),
            TrustLevel::Restricted,
            TrustStore::for_project_dir(&proj_dir),
        );
        wt.set_level(TrustLevel::Trusted);
        // A fresh store reading the project's file sees the decision.
        assert_eq!(
            TrustStore::for_project_dir(&proj_dir).level(),
            TrustLevel::Trusted
        );
    }

    #[test]
    fn set_store_adopts_new_projects_persisted_level() {
        let tmp = tempfile::tempdir().unwrap();
        let a = tmp.path().join("a");
        let b = tmp.path().join("b");
        TrustStore::for_project_dir(&b)
            .record(TrustLevel::Blocked)
            .unwrap();

        let wt = WorkspaceTrust::new_persistent(
            Some(a.clone()),
            TrustLevel::Trusted,
            TrustStore::for_project_dir(&a),
        );
        assert_eq!(wt.level(), TrustLevel::Trusted);
        // Switching to project b adopts b's stored decision.
        wt.set_root(Some(b.clone()));
        wt.set_store(Some(TrustStore::for_project_dir(&b)));
        assert_eq!(wt.level(), TrustLevel::Blocked);
    }

    #[test]
    fn in_memory_set_level_does_not_require_store() {
        // The non-persistent constructor must never touch disk.
        let wt = WorkspaceTrust::new(Some(PathBuf::from("/home/u/proj")), TrustLevel::Restricted);
        wt.set_level(TrustLevel::Blocked);
        assert_eq!(wt.level(), TrustLevel::Blocked);
    }

    #[test]
    fn set_store_to_undecided_project_resets_to_default() {
        let tmp = tempfile::tempdir().unwrap();
        let a = tmp.path().join("a");
        let b = tmp.path().join("b"); // never recorded
        TrustStore::for_project_dir(&a)
            .record(TrustLevel::Trusted)
            .unwrap();
        let wt = WorkspaceTrust::new_persistent(
            Some(a.clone()),
            TrustLevel::Trusted,
            TrustStore::for_project_dir(&a),
        );
        assert_eq!(wt.level(), TrustLevel::Trusted);
        // Switching to an undecided project must not inherit Trusted.
        wt.set_store(Some(TrustStore::for_project_dir(&b)));
        assert_eq!(wt.level(), TrustLevel::default());
        assert_eq!(TrustLevel::default(), TrustLevel::Restricted);
    }

    #[test]
    fn executable_content_detection() {
        let tmp = tempfile::tempdir().unwrap();
        let empty = tmp.path().join("empty");
        std::fs::create_dir_all(&empty).unwrap();
        assert!(!workspace_has_executable_content(&StdFileSystem, &empty));

        let envrc = tmp.path().join("envrc");
        std::fs::create_dir_all(&envrc).unwrap();
        std::fs::write(envrc.join(".envrc"), "use flake\n").unwrap();
        assert!(workspace_has_executable_content(&StdFileSystem, &envrc));

        let venv = tmp.path().join("venv");
        std::fs::create_dir_all(venv.join(".venv")).unwrap();
        assert!(workspace_has_executable_content(&StdFileSystem, &venv));

        let dotnet = tmp.path().join("dotnet");
        std::fs::create_dir_all(&dotnet).unwrap();
        std::fs::write(dotnet.join("App.csproj"), "<Project/>\n").unwrap();
        assert!(workspace_has_executable_content(&StdFileSystem, &dotnet));
    }

    #[test]
    fn executable_content_markers_lists_what_triggered() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::write(root.join(".envrc"), "use flake\n").unwrap();
        std::fs::write(root.join("mise.toml"), "[tools]\n").unwrap();
        std::fs::create_dir_all(root.join(".venv")).unwrap();
        std::fs::create_dir_all(root.join(".devcontainer")).unwrap();
        std::fs::write(root.join(".devcontainer").join("devcontainer.json"), "{}\n").unwrap();
        std::fs::write(root.join("App.csproj"), "<Project/>\n").unwrap();

        let markers = executable_content_markers(&StdFileSystem, root);
        for expected in [
            ".envrc",
            "mise.toml",
            ".venv",
            "devcontainer.json",
            "App.csproj",
        ] {
            assert!(
                markers.iter().any(|m| m == expected),
                "expected '{expected}' in {markers:?}"
            );
        }

        // A plain folder reports nothing.
        let empty = tmp.path().join("empty");
        std::fs::create_dir_all(&empty).unwrap();
        assert!(executable_content_markers(&StdFileSystem, &empty).is_empty());
    }

    // === detect_env (the single activation-detection entry point) ===

    use crate::config::{default_env_detectors, EnvKind};
    use crate::model::filesystem::StdFileSystem;

    fn detect_default(root: &Path) -> Option<DetectedEnv> {
        detect_env(&StdFileSystem, root, &default_env_detectors())
    }

    #[test]
    fn detect_env_none_for_plain_folder() {
        let tmp = tempfile::tempdir().unwrap();
        assert_eq!(detect_default(tmp.path()), None);
    }

    #[test]
    fn detect_env_venv_requires_an_interpreter() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        // A bare `.venv` dir with no interpreter must NOT detect as activatable
        // (the trust marker scan still flags it, but activation needs evidence).
        std::fs::create_dir_all(root.join(".venv")).unwrap();
        assert_eq!(detect_default(root), None);
        assert!(executable_content_markers(&StdFileSystem, root)
            .iter()
            .any(|m| m == ".venv"));

        // Add an interpreter → now it's an activatable path-only env.
        std::fs::create_dir_all(root.join(".venv/bin")).unwrap();
        std::fs::write(root.join(".venv/bin/python"), "").unwrap();
        let det = detect_default(root).expect("venv detected");
        assert_eq!(det.name, ".venv");
        assert_eq!(det.kind, EnvKind::PathOnly);
        // Relative path (recipe runs in the workspace root) — no absolute-path
        // interpolation, so no shell-injection surface.
        assert_eq!(det.snippet, "source .venv/bin/activate");
    }

    #[test]
    fn detect_env_direnv_and_mise_are_shell() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::write(root.join(".envrc"), "use flake\n").unwrap();
        let det = detect_default(root).expect("direnv detected");
        assert_eq!(det.name, "direnv");
        assert_eq!(det.kind, EnvKind::Shell);
        assert_eq!(det.snippet, "eval \"$(direnv export bash)\"");

        let mise = tmp.path().join("mise");
        std::fs::create_dir_all(&mise).unwrap();
        std::fs::write(mise.join(".tool-versions"), "python 3.12\n").unwrap();
        let det = detect_default(&mise).expect("mise detected");
        assert_eq!(det.name, "mise");
        assert_eq!(det.kind, EnvKind::Shell);
    }

    #[test]
    fn detect_env_pipenv_and_poetry() {
        let tmp = tempfile::tempdir().unwrap();
        let pip = tmp.path().join("pip");
        std::fs::create_dir_all(&pip).unwrap();
        std::fs::write(pip.join("Pipfile"), "[packages]\n").unwrap();
        assert_eq!(detect_default(&pip).map(|d| d.name), Some("pipenv".into()));

        let poetry = tmp.path().join("poetry");
        std::fs::create_dir_all(&poetry).unwrap();
        std::fs::write(poetry.join("poetry.lock"), "\n").unwrap();
        assert_eq!(
            detect_default(&poetry).map(|d| d.name),
            Some("poetry".into())
        );
    }

    #[test]
    fn detect_env_first_detector_wins() {
        // A folder with both a real `.venv` and an `.envrc` resolves to the
        // first matching detector in the list (venv precedes direnv).
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::create_dir_all(root.join(".venv/bin")).unwrap();
        std::fs::write(root.join(".venv/bin/python3"), "").unwrap();
        std::fs::write(root.join(".envrc"), "\n").unwrap();
        assert_eq!(detect_default(root).map(|d| d.name), Some(".venv".into()));
    }

    #[test]
    fn detect_env_honors_custom_config() {
        // A user-defined detector is respected — detection is data-driven.
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::write(root.join(".nvmrc"), "20\n").unwrap();
        let detectors = vec![crate::config::EnvDetector {
            name: "node".into(),
            markers: vec![".nvmrc".into()],
            kind: EnvKind::Shell,
            snippet: "eval \"$(fnm env)\"".into(),
            require: vec![],
        }];
        let det = detect_env(&StdFileSystem, root, &detectors).expect("custom env detected");
        assert_eq!(det.name, "node");
        assert_eq!(det.snippet, "eval \"$(fnm env)\"");
    }

    /// A level a person chose is "chosen"; the stand-in of a folder nobody
    /// has decided about is not.
    #[test]
    fn only_a_level_a_person_set_is_chosen() {
        let tmp = tempfile::tempdir().unwrap();
        let trust = WorkspaceTrust::new(None, TrustLevel::Restricted);
        trust.set_store(Some(TrustStore::for_project_dir(tmp.path())));
        assert_eq!(trust.level(), TrustLevel::Restricted);
        assert!(!trust.is_chosen(), "an undecided folder");

        trust.set_level(TrustLevel::Trusted);
        assert!(trust.is_chosen());
        assert!(TrustStore::for_project_dir(tmp.path()).is_chosen());

        trust.set_level_transient(TrustLevel::Restricted);
        assert!(!trust.is_chosen());
    }

    /// Older versions trusted a folder with no project files without asking,
    /// and recorded that. The folder may have gained project files since:
    /// such a record is no decision, and the folder is asked about.
    #[test]
    fn trust_fresh_once_gave_by_itself_is_no_decision() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(
            tmp.path().join("trust.json"),
            r#"{ "level": "trusted", "automatic": true }"#,
        )
        .unwrap();
        let store = TrustStore::for_project_dir(tmp.path());
        assert!(!store.is_decided());
        assert!(!store.is_chosen());
        let trust = WorkspaceTrust::new(None, TrustLevel::Restricted);
        trust.set_store(Some(store));
        assert_eq!(trust.level(), TrustLevel::Restricted);
        assert!(!trust.is_chosen());
    }

    /// `for_session` trusts nothing by itself, however plain the folder.
    #[test]
    fn a_new_session_in_an_undecided_plain_folder_is_restricted() {
        let root = tempfile::tempdir().unwrap();
        let state = tempfile::tempdir().unwrap();
        std::fs::write(root.path().join("notes.md"), "# notes").unwrap();
        let trust =
            WorkspaceTrust::for_session(root.path(), TrustStore::for_project_dir(state.path()));
        assert_eq!(trust.level(), TrustLevel::Restricted);
        assert!(!trust.is_chosen());
    }

    /// A repository's configuration names programs git runs, so under
    /// Restricted git does not run inside one; outside any repository it
    /// still does.
    #[test]
    fn restricted_runs_git_only_outside_a_repository() {
        let plain = tempfile::tempdir().unwrap();
        let t = WorkspaceTrust::new(Some(plain.path().to_path_buf()), TrustLevel::Restricted);
        assert_eq!(t.decide("git", None), SpawnDecision::Allow);

        let repo = tempfile::tempdir().unwrap();
        std::fs::create_dir(repo.path().join(".git")).unwrap();
        std::fs::create_dir(repo.path().join("src")).unwrap();
        let t = WorkspaceTrust::new(Some(repo.path().to_path_buf()), TrustLevel::Restricted);
        for (cmd, cwd) in [
            ("git", None),
            ("git", Some("src")),
            ("/usr/bin/git", None),
            ("GIT.EXE", None),
        ] {
            assert!(
                matches!(t.decide(cmd, cwd), SpawnDecision::Deny(_)),
                "{cmd} {cwd:?} runs in a repository"
            );
        }
        // Not git, and so not the repository's to configure.
        assert_eq!(t.decide("rg", None), SpawnDecision::Allow);
        assert_eq!(t.decide("gitk-like", None), SpawnDecision::Allow);
        // A worktree or submodule: `.git` is a file.
        let wt = tempfile::tempdir().unwrap();
        std::fs::write(wt.path().join(".git"), "gitdir: /elsewhere").unwrap();
        let t = WorkspaceTrust::new(Some(wt.path().to_path_buf()), TrustLevel::Restricted);
        assert!(matches!(t.decide("git", None), SpawnDecision::Deny(_)));

        let t = WorkspaceTrust::new(Some(repo.path().to_path_buf()), TrustLevel::Trusted);
        assert_eq!(t.decide("git", None), SpawnDecision::Allow);
    }

    /// Git can be pointed at a repository other than the folder it runs in
    /// (`-C`, `--git-dir`, `--work-tree`); that repository's configuration
    /// is what it would read, so it is what decides.
    #[test]
    fn restricted_git_pointed_at_a_repository_is_refused() {
        let plain = tempfile::tempdir().unwrap();
        let repo = tempfile::tempdir().unwrap();
        std::fs::create_dir(repo.path().join(".git")).unwrap();
        std::fs::create_dir(repo.path().join("src")).unwrap();
        let t = WorkspaceTrust::new(Some(plain.path().to_path_buf()), TrustLevel::Restricted);
        let r = repo.path().to_str().unwrap().to_string();
        let args = |a: &[&str]| a.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        assert_eq!(
            t.decide_with("git", &args(&["status"]), None),
            SpawnDecision::Allow,
            "outside any repository"
        );
        for a in [
            args(&["-C", &r, "status"]),
            args(&["-C", &r, "-C", "src", "status"]),
            args(&["--git-dir", "/elsewhere/.git", "log"]),
            args(&["--git-dir=/elsewhere/.git", "log"]),
            args(&["--work-tree", &r, "status"]),
            args(&["-c", "core.pager=cat", "-C", &r, "log"]),
            args(&["--attr-source", "HEAD", "-C", &r, "status"]),
        ] {
            assert!(
                matches!(t.decide_with("git", &a, None), SpawnDecision::Deny(_)),
                "git {a:?}"
            );
        }
        // After the subcommand, `-C` is the subcommand's own.
        assert_eq!(
            t.decide_with("git", &args(&["grep", "-C", &r, "x"]), None),
            SpawnDecision::Allow
        );
    }

    /// A folder on another machine is not looked at on this one's disk: git
    /// there may be in a repository whatever this computer holds at the
    /// same path, so a restricted one does not run it.
    #[test]
    fn restricted_git_in_a_folder_on_another_machine_is_refused() {
        let plain = tempfile::tempdir().unwrap();
        let t = WorkspaceTrust::new(Some(plain.path().to_path_buf()), TrustLevel::Restricted);
        assert_eq!(t.decide("git", None), SpawnDecision::Allow);
        t.set_remote(true);
        assert!(matches!(t.decide("git", None), SpawnDecision::Deny(_)));
        assert_eq!(t.decide("rg", None), SpawnDecision::Allow);
        t.set_level(TrustLevel::Trusted);
        assert_eq!(t.decide("git", None), SpawnDecision::Allow);
    }

    /// A change and back between two looks is still seen: the count of
    /// level changes moves even where the level is what it was. Choosing
    /// the level it already has is no change.
    #[test]
    fn a_change_and_back_is_counted() {
        let t = WorkspaceTrust::new(None, TrustLevel::Trusted);
        let before = (t.level(), t.level_changes());
        t.set_level(TrustLevel::Restricted);
        t.set_level(TrustLevel::Trusted);
        assert_eq!(t.level(), before.0);
        assert_eq!(t.level_changes(), before.1 + 2);
        t.set_level(TrustLevel::Trusted);
        t.set_level_transient(TrustLevel::Trusted);
        assert_eq!(t.level_changes(), before.1 + 2, "no change");
    }

    /// A question put off, and what was wanted, are about one folder: the
    /// trust pointed at another one asks about that one afresh. Pointed at
    /// the same one again, nothing changes.
    #[test]
    fn set_store_to_another_folder_forgets_the_put_off_question() {
        let tmp = tempfile::tempdir().unwrap();
        let a = tmp.path().join("a");
        let b = tmp.path().join("b");
        let trust = WorkspaceTrust::new(Some(a.clone()), TrustLevel::Restricted);
        trust.set_store(Some(TrustStore::for_project_dir(&a)));
        trust.request("git");
        trust.not_now();
        assert!(trust.is_put_off());

        trust.set_store(Some(TrustStore::for_project_dir(&a)));
        assert!(trust.is_put_off(), "the same folder");

        trust.set_root(Some(b.clone()));
        trust.set_store(Some(TrustStore::for_project_dir(&b)));
        assert!(!trust.is_put_off());
        assert!(trust.wanted().is_empty());
        trust.request("pylsp");
        assert_eq!(trust.wanted(), ["pylsp"]);
    }

    /// What is refused for want of a decision is noted, once each, for the
    /// editor to ask about; after a decision nothing is.
    #[test]
    fn a_refusal_in_an_undecided_folder_asks_for_trust() {
        let repo = tempfile::tempdir().unwrap();
        let state = tempfile::tempdir().unwrap();
        std::fs::create_dir(repo.path().join(".git")).unwrap();
        let trust =
            WorkspaceTrust::for_session(repo.path(), TrustStore::for_project_dir(state.path()));
        let venv_python = repo.path().join(".venv/bin/python");
        let venv_python = venv_python.to_str().unwrap();

        assert_eq!(trust.decide("rg", None), SpawnDecision::Allow);
        assert!(trust.wanted().is_empty(), "nothing was refused");

        assert!(matches!(trust.decide("git", None), SpawnDecision::Deny(_)));
        assert!(matches!(trust.decide("git", None), SpawnDecision::Deny(_)));
        assert!(matches!(
            trust.decide(venv_python, None),
            SpawnDecision::Deny(_)
        ));
        trust.request("rust-analyzer");
        assert_eq!(trust.wanted(), ["git", "python", "rust-analyzer"]);

        // "Keep restricted" is an answer: refusals go on, the asking stops.
        trust.set_level(TrustLevel::Restricted);
        assert!(matches!(trust.decide("git", None), SpawnDecision::Deny(_)));
        trust.request("rust-analyzer");
        assert!(trust.wanted().is_empty());
    }

    /// What is wanted stays listed after one client took it, so another
    /// (a browser joining later) can ask too, and every change is told to
    /// the observers, until a person answers.
    #[test]
    fn what_is_wanted_stays_until_answered_and_each_change_is_told() {
        let repo = tempfile::tempdir().unwrap();
        let state = tempfile::tempdir().unwrap();
        let trust =
            WorkspaceTrust::for_session(repo.path(), TrustStore::for_project_dir(state.path()));
        let told = Arc::new(std::sync::Mutex::new(Vec::new()));
        {
            let told = told.clone();
            trust.on_change(move |t| {
                told.lock()
                    .unwrap()
                    .push((t.level(), t.is_chosen(), t.wanted()));
                true
            });
        }

        trust.request("git");
        trust.request("git");
        assert_eq!(trust.wanted(), ["git"]);
        trust.request("rust-analyzer");
        assert_eq!(trust.wanted(), ["git", "rust-analyzer"], "still wanted");

        trust.set_level(TrustLevel::Trusted);
        assert!(trust.wanted().is_empty(), "answered");
        assert_eq!(
            *told.lock().unwrap(),
            [
                (TrustLevel::Restricted, false, vec!["git".to_string()]),
                (
                    TrustLevel::Restricted,
                    false,
                    vec!["git".to_string(), "rust-analyzer".to_string()]
                ),
                (TrustLevel::Trusted, true, vec![]),
            ],
            "a repeated request is no change"
        );
    }

    /// Putting the question off clears what is wanted, tells the observers,
    /// and stops the asking for the session; an observer that is done with
    /// is dropped.
    #[test]
    fn putting_the_question_off_is_told_and_stops_the_asking() {
        let repo = tempfile::tempdir().unwrap();
        let state = tempfile::tempdir().unwrap();
        let trust =
            WorkspaceTrust::for_session(repo.path(), TrustStore::for_project_dir(state.path()));
        let calls = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        {
            let calls = calls.clone();
            trust.on_change(move |_| {
                calls.fetch_add(1, Ordering::Relaxed);
                false
            });
        }
        trust.request("git");
        assert!(!trust.is_put_off());
        trust.not_now();
        assert!(trust.is_put_off());
        assert!(trust.wanted().is_empty());
        trust.request("git");
        assert!(trust.wanted().is_empty(), "not asked again this session");
        assert!(!trust.is_chosen(), "still undecided");
        assert_eq!(calls.load(Ordering::Relaxed), 1, "dropped once done");
    }

    /// A trust file written before levels were marked as Fresh's own reads
    /// as the user's choice, as it was.
    #[test]
    fn an_older_trust_file_counts_as_chosen() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("trust.json"), r#"{ "level": "trusted" }"#).unwrap();
        let store = TrustStore::for_project_dir(tmp.path());
        assert!(store.is_chosen());
        let trust = WorkspaceTrust::new(None, TrustLevel::Restricted);
        trust.set_store(Some(store));
        assert!(trust.is_chosen());
    }

    /// A folder of test files, and the store of a folder in it.
    fn project(
        files: &[&str],
    ) -> (
        tempfile::TempDir,
        PathBuf,
        crate::config_io::DirectoryContext,
    ) {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().canonicalize().unwrap().join("proj");
        for file in files {
            let path = root.join(file);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, "").unwrap();
        }
        let dirs = crate::config_io::DirectoryContext::for_testing(tmp.path());
        (tmp, root, dirs)
    }

    #[test]
    fn files_go_by_the_trust_of_their_own_project() {
        use TrustLevel::{Blocked, Restricted, Trusted};
        let (_tmp, root, dirs) = project(&[
            "ws/Cargo.toml",
            "ws/src/a.rs",
            "ws/dep/.git/HEAD",
            "ws/dep/src/a.rs",
            "other/Cargo.toml",
            "other/src/a.rs",
            "plain/a.txt",
        ]);
        let at = |dir: &str| store_for_workspace(&dirs, &StdFileSystem, &root.join(dir));
        // (workspace, its recorded level, file's folder, a folder decided on
        // and its level) -> (level, undecided, decided separately)
        #[rustfmt::skip]
        let cases = [
            ("ws", None, "ws/src", None, (Restricted, true, false)),
            ("ws", Some(Trusted), "ws/src", None, (Trusted, false, false)),
            // A folder in a project shares the project's decision.
            ("ws/src", Some(Trusted), "ws", None, (Trusted, false, false)),
            // A repository inside: covered, unless decided otherwise.
            ("ws", Some(Trusted), "ws/dep/src", None, (Trusted, false, false)),
            ("ws", None, "ws/dep/src", None, (Restricted, true, false)),
            ("ws", Some(Trusted), "ws/dep/src", Some(("ws/dep", Restricted)), (Restricted, false, true)),
            ("ws", None, "ws/dep/src", Some(("ws/dep", Trusted)), (Trusted, false, true)),
            // Outside: its own decision.
            ("ws", Some(Trusted), "other/src", None, (Restricted, true, true)),
            ("ws", None, "other/src", None, (Restricted, true, true)),
            ("ws", None, "other/src", Some(("other", Trusted)), (Trusted, false, true)),
            ("ws", Some(Trusted), "other/src", Some(("other/src", Blocked)), (Blocked, false, true)),
            ("plain", None, "other/src", None, (Restricted, true, true)),
            // Also from a workspace the user restricted, but not a blocked one.
            ("ws", Some(Restricted), "other/src", Some(("other", Trusted)), (Trusted, false, true)),
            ("ws", Some(Restricted), "other/src", None, (Restricted, true, true)),
            ("ws", Some(Blocked), "other/src", Some(("other", Trusted)), (Blocked, false, false)),
            // In no project: the workspace's.
            ("ws", Some(Trusted), "plain", None, (Trusted, false, false)),
            ("ws", None, "plain", None, (Restricted, true, false)),
        ];
        for (ws, ws_level, dir, other, expected) in cases {
            // The previous case's decisions.
            drop(std::fs::remove_dir_all(&dirs.data_dir));
            if let Some(level) = ws_level {
                at(ws).record(level).unwrap();
            }
            if let Some((folder, level)) = other {
                at(folder).record(level).unwrap();
            }
            let trust = WorkspaceTrust::for_session(&root.join(ws), at(ws));
            let got = trust.of(&StdFileSystem, &root.join(dir));
            assert_eq!(
                (got.level, got.undecided, got.other.is_some()),
                expected,
                "{ws} {ws_level:?}, file in {dir}, {other:?}"
            );
        }
    }

    /// Deciding about a folder in a project decides about the project; one
    /// decided on separately keeps that decision.
    #[test]
    fn a_folder_in_a_project_shares_its_decision() {
        let (_tmp, root, dirs) = project(&["repo/.git/HEAD", "repo/src/a.rs", "repo/dep/b.rs"]);
        let open = |dir: &str| {
            let root = root.join(dir);
            WorkspaceTrust::for_session(&root, store_for_workspace(&dirs, &StdFileSystem, &root))
        };
        let src = open("repo/src");
        assert_eq!(src.folder(), Some(root.join("repo")));
        src.set_level(TrustLevel::Trusted);
        for dir in ["repo", "repo/src", "repo/dep"] {
            assert_eq!(open(dir).level(), TrustLevel::Trusted, "{dir}");
        }
        store_at(&dirs, &StdFileSystem, &root.join("repo/dep"))
            .record(TrustLevel::Blocked)
            .unwrap();
        assert_eq!(open("repo/dep").level(), TrustLevel::Blocked);
        assert_eq!(open("repo").level(), TrustLevel::Trusted);
    }

    /// What works on files opened from another project goes by that project,
    /// and asks about it when the user opened the file.
    #[test]
    fn programs_go_by_the_project_of_the_files_they_work_on() {
        let (_tmp, root, dirs) = project(&[
            "ws/.git/HEAD",
            "ws/tool",
            "other/.git/HEAD",
            "other/src/a.rs",
            "other/tool",
        ]);
        let ws = root.join("ws");
        let trust =
            WorkspaceTrust::for_session(&ws, store_for_workspace(&dirs, &StdFileSystem, &ws));
        let src = root.join("other/src");
        let cwd = src.to_str().unwrap();
        let runs =
            |command: &str, cwd: &str| trust.decide(command, Some(cwd)) == SpawnDecision::Allow;

        trust.set_level(TrustLevel::Trusted);
        assert!(runs("git", cwd), "no file was opened from it");
        trust.opened(&StdFileSystem, &src, false);
        assert!(!runs("git", cwd));
        assert!(runs("rg", cwd));
        assert!(runs("git", ws.to_str().unwrap()));
        assert!(trust.questions().is_empty(), "only visited");

        trust.opened(&StdFileSystem, &src, true);
        assert!(!runs("git", cwd));
        let args = ["-C", cwd, "status"].map(String::from);
        assert!(matches!(
            trust.decide_with("git", &args, ws.to_str()),
            SpawnDecision::Deny(_)
        ));
        let other = root.join("other");
        let question = Question {
            folder: other.clone(),
            own: false,
            programs: vec!["git".into()],
        };
        assert_eq!(trust.questions(), [question]);

        let changes = trust.project_changes();
        assert!(trust.answer(Some(&other), TrustLevel::Trusted));
        assert!(trust.questions().is_empty());
        assert_ne!(trust.project_changes(), changes);
        assert!(runs("git", cwd) && runs("../tool", cwd));

        // Its trust is not the workspace's, and the other way round.
        trust.set_level(TrustLevel::Restricted);
        assert!(runs("git", cwd) && runs("../tool", cwd));
        assert!(!runs("git", ws.to_str().unwrap()));
        assert!(!runs(ws.join("tool").to_str().unwrap(), cwd));
        trust.set_level(TrustLevel::Blocked);
        assert!(!runs("rg", cwd));
    }

    #[test]
    fn putting_off_another_project_asks_no_more_about_it() {
        let (_tmp, root, dirs) = project(&["ws/a", "other/Cargo.toml"]);
        let ws = root.join("ws");
        let trust =
            WorkspaceTrust::for_session(&ws, store_for_workspace(&dirs, &StdFileSystem, &ws));
        let other = root.join("other");
        trust.opened(&StdFileSystem, &other, true);
        trust.request_in(Some(&other), "rust-analyzer");
        trust.request("git");
        assert_eq!(trust.questions().len(), 2);
        trust.put_off(Some(&other));
        trust.request_in(Some(&other), "rust-analyzer");
        let questions = trust.questions();
        assert!(questions.len() == 1 && questions[0].own, "{questions:?}");
        assert!(!trust.other_projects()[0].chosen, "still undecided");
    }

    /// The home folder's contents are not one project.
    #[test]
    fn the_home_folder_is_nobodys_project() {
        let Some(home) = ::dirs::home_dir() else {
            return;
        };
        assert!(project_folders(&StdFileSystem, &home).is_empty());
    }

    #[test]
    fn default_level_governs_only_folders_the_user_did_not_decide() {
        let (_tmp, root, dirs) = project(&["a/Cargo.toml", "b/Cargo.toml"]);
        let open = |dir: &str| {
            let root = root.join(dir);
            WorkspaceTrust::for_session(&root, store_for_workspace(&dirs, &StdFileSystem, &root))
        };
        open("b").set_level(TrustLevel::Blocked);
        std::fs::create_dir_all(&dirs.config_dir).unwrap();
        for (name, level) in [
            ("trusted", TrustLevel::Trusted),
            ("restricted", TrustLevel::Restricted),
            ("blocked", TrustLevel::Blocked),
        ] {
            let config = format!(r#"{{"workspace_trust": {{"default_level": "{name}"}}}}"#);
            std::fs::write(dirs.config_path(), config).unwrap();
            let a = open("a");
            assert_eq!((a.level(), a.is_chosen()), (level, true));
            a.request("git");
            assert!(a.wanted().is_empty(), "{name}: not asked about");
            assert_eq!(open("b").level(), TrustLevel::Blocked);
        }
        // Never recorded: without the setting the folder is undecided again.
        std::fs::write(dirs.config_path(), "{}").unwrap();
        let a = open("a");
        assert_eq!((a.level(), a.is_chosen()), (TrustLevel::Restricted, false));

        // Set while the folders are open.
        a.request("git");
        a.set_default(TrustLevel::Trusted);
        assert_eq!((a.level(), a.is_chosen()), (TrustLevel::Trusted, true));
        assert!(a.wanted().is_empty());
        let b = open("b");
        b.set_default(TrustLevel::Trusted);
        assert_eq!(b.level(), TrustLevel::Blocked);
    }
}
