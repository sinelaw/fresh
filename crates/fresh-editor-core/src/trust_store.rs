//! Which folders the user trusts: the recorded decision for a folder, and
//! which record governs it. Kept here, beside the config, because the config
//! needs it: what a repository's own config may set depends on it
//! ([`crate::config_io::ConfigResolver`]). What a level lets *run* is decided
//! in the editor (`services::workspace_trust`).

use crate::config::DefaultTrustLevel;
use crate::model::host_path::AsHostPath;
use std::collections::BTreeMap;
use std::io;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;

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
    pub fn from_u8(v: u8) -> Self {
        match v {
            1 => TrustLevel::Trusted,
            2 => TrustLevel::Blocked,
            // 0 and any unexpected value fall back to the safe default.
            _ => TrustLevel::Restricted,
        }
    }

    pub fn as_u8(self) -> u8 {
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
    /// Picked by a person. Records from before this field can be trust an
    /// older version gave by itself, so a "trusted" one without it is no decision.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    chosen: bool,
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
    pub path: PathBuf,
    /// The folder the decision is about.
    pub folder: Option<PathBuf>,
    /// The level the user's config gives folders they made no decision for
    /// (`workspace_trust.default_level`); `None` asks. Never written to
    /// `path`, so changing the setting changes every such folder.
    pub default: Option<TrustLevel>,
    /// Where every folder's decision is kept, to look up other projects'
    /// than this one ([`WorkspaceTrust::of`]).
    pub dirs: Option<crate::config_io::DirectoryContext>,
}

/// Counts the decisions made in this process, so that what was worked out
/// from earlier ones is worked out again.
static DECISIONS: AtomicU64 = AtomicU64::new(0);

/// Decisions that could not be written (a read-only or full disk), by the
/// file they belong in: they hold for this process, so that everything that
/// goes by the record goes by the same level as the running editor.
static UNSAVED: Mutex<BTreeMap<PathBuf, TrustLevel>> = Mutex::new(BTreeMap::new());

fn unsaved() -> std::sync::MutexGuard<'static, BTreeMap<PathBuf, TrustLevel>> {
    UNSAVED.lock().unwrap_or_else(|e| e.into_inner())
}

/// Count a decision a caller has just recorded. See [`DECISIONS`].
pub fn decision_made() {
    DECISIONS.fetch_add(1, Ordering::Relaxed);
}

/// See [`DECISIONS`].
pub fn decisions_made() -> u64 {
    DECISIONS.load(Ordering::Relaxed)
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
        if let Some(&level) = unsaved().get(&self.path) {
            return Some(StoredTrust {
                level,
                automatic: false,
                chosen: true,
            });
        }
        let text = std::fs::read_to_string(&self.path).ok()?;
        serde_json::from_str::<StoredTrust>(&text)
            .ok()
            .filter(|s| !s.automatic && (s.chosen || s.level != TrustLevel::Trusted))
    }

    /// Whether an older version left this project trusted without saying who
    /// decided it: no decision now (see [`Self::recorded`]), and worth
    /// telling the user, whose project was trusted until they updated.
    pub fn was_trusted_by_an_older_version(&self) -> bool {
        std::fs::read_to_string(&self.path)
            .ok()
            .and_then(|text| serde_json::from_str::<StoredTrust>(&text).ok())
            .is_some_and(|s| s.level == TrustLevel::Trusted && !s.chosen && !s.automatic)
    }

    /// Record `level` for this project, written atomically (a pid-tagged temp
    /// file, then rename, so a half-written file is never observed and two
    /// processes don't clobber each other's temp). One that can't be written
    /// is an error, and holds until the editor quits.
    pub fn record(&self, level: TrustLevel) -> io::Result<()> {
        let written = self.write(level);
        match &written {
            Ok(()) => unsaved().remove(&self.path),
            Err(_) => unsaved().insert(self.path.clone(), level),
        };
        decision_made();
        written
    }

    fn write(&self, level: TrustLevel) -> io::Result<()> {
        if let Some(parent) = self.path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        let json = serde_json::to_string_pretty(&StoredTrust {
            level,
            automatic: false,
            chosen: true,
        })
        .map_err(io::Error::other)?;
        let tmp = self
            .path
            .with_extension(format!("json.{}.tmp", std::process::id()));
        std::fs::write(&tmp, json.as_bytes())?;
        std::fs::rename(&tmp, &self.path)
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

/// The trust store of the project around `dir`, if it is in one.
pub fn project_store(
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
pub fn store_at(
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

pub fn parent_of(fs: &dyn crate::model::filesystem::FileSystem, dir: &Path) -> Option<PathBuf> {
    fs.at(dir.as_host())
        .parent()
        .map(|p| p.as_path().to_path_buf())
}

/// The folders from `dir` up to that of the project it is in, the nearest
/// first: the git repository around it, else the nearest folder with project
/// files. Empty when it is in none. The home folder and those above it are
/// nobody's project: a `~/package.json`, or dotfiles kept in `~/.git`, must
/// not make one decision cover everything the user downloads.
pub fn project_folders(fs: &dyn crate::model::filesystem::FileSystem, dir: &Path) -> Vec<PathBuf> {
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
    // The repository must name this checkout too, as git writes it: a `.git`
    // file alone is only the folder's own word, and one in a downloaded
    // archive could borrow the trust of any repository whose path it guesses.
    let worktrees = fs.at(common_dir.as_host()).join_rel("worktrees");
    let registered = same_folder(
        fs,
        &parent_of(fs, &git_dir)?,
        worktrees.as_host_path().as_path(),
    ) && String::from_utf8(
        fs.read_file(
            fs.at(git_dir.as_host())
                .join_name(std::ffi::OsStr::new("gitdir"))
                .as_host_path(),
        )
        .ok()?,
    )
    .ok()
    .map(|checkout| resolve_git_pointer(fs, &git_dir, checkout.trim()))
    .and_then(|checkout| parent_of(fs, &checkout))
    .is_some_and(|checkout| same_folder(fs, &checkout, root));
    if !registered {
        return None;
    }
    // A degenerate pointer that resolves back to this checkout is identity —
    // report `None` so the caller keeps `root` untouched.
    let here = fs.at(root.as_host()).normalize().into_path_buf();
    (main_root != here).then_some(main_root)
}

/// Whether `a` and `b` are one folder, however each is spelled.
fn same_folder(fs: &dyn crate::model::filesystem::FileSystem, a: &Path, b: &Path) -> bool {
    let real = |p: &Path| match fs.canonicalize(p.as_host()) {
        Ok(real) => fs.at(real.as_host_path()).normalize().into_path_buf(),
        Err(_) => fs.at(p.as_host()).normalize().into_path_buf(),
    };
    a == b || real(a) == real(b)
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    /// A worktree goes by its repository's decision only if the repository
    /// names it: a folder's `.git` file can claim any.
    #[test]
    fn a_folder_borrows_no_trust_by_naming_a_repository() {
        let tmp = tempfile::tempdir().unwrap();
        let base = tmp.path().canonicalize().unwrap();
        let (repo, tree, fake) = (base.join("repo"), base.join("tree"), base.join("fake"));
        let registered = repo.join(".git/worktrees/tree");
        for dir in [&registered, &tree, &fake] {
            std::fs::create_dir_all(dir).unwrap();
        }
        let write = |path: PathBuf, text: String| std::fs::write(path, text).unwrap();
        write(registered.join("commondir"), "../..\n".into());
        write(
            registered.join("gitdir"),
            format!("{}\n", tree.join(".git").display()),
        );
        let pointer = format!("gitdir: {}\n", registered.display());
        write(tree.join(".git"), pointer.clone());
        assert_eq!(trust_owner_root(&StdFileSystem, &tree), repo);

        write(fake.join(".git"), pointer);
        assert_eq!(trust_owner_root(&StdFileSystem, &fake), fake);
        // Its own git directory, which claims to share the repository's.
        std::fs::create_dir(fake.join("git")).unwrap();
        write(fake.join(".git"), "gitdir: git\n".into());
        write(
            fake.join("git/commondir"),
            format!("{}\n", repo.join(".git").display()),
        );
        write(
            fake.join("git/gitdir"),
            format!("{}\n", fake.join(".git").display()),
        );
        assert_eq!(trust_owner_root(&StdFileSystem, &fake), fake);
    }
}
