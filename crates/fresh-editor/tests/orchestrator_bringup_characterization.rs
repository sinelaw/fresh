//! Specification tests for the orchestrator bring-up flow.
//!
//! Sessions are the directories themselves: one per directory,
//! discovered at boot from the per-dir workspace cache
//! (`<data>/orchestrator/../workspaces/*.json`). There is no central
//! windows.json any more (it was dropped; a legacy one is migrated into
//! the workspace files and retired on first read).
//!
//! The spec (CLI dir matched by `root`):
//!   * `fresh <dir>` foregrounds the window rooted at `<dir>`; a
//!     worktree session (root != `<dir>`) is NEVER foregrounded by
//!     passing the project dir — it stays an inactive shell, divable
//!     via the orchestrator.
//!   * passing a worktree dir foregrounds the session rooted there.
//!   * sessions for other directories are preserved as inactive shells.
//!   * a directory that no longer exists is garbage-collected, not
//!     surfaced as a session.
//!
//! Plugins are disabled so the tests exercise only the Rust core path.

use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::StdFileSystem;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use tempfile::TempDir;
use fresh::model::filesystem::Canonical;

/// The set of temp dirs a bring-up scenario plays out in. `data_root`
/// is what `DirectoryContext::for_testing` is rooted at; the editor's
/// data dir is therefore `data_root/data`.
struct Scenario {
    // Held purely for their `Drop` guard: these `TempDir`s keep the on-disk
    // directories alive for the test's lifetime. The tests navigate via the
    // canonicalized paths below, so the handles themselves are never read.
    #[allow(dead_code)]
    project: TempDir,
    #[allow(dead_code)]
    worktree: TempDir,
    #[allow(dead_code)]
    other: TempDir,
    data_root: TempDir,
    project_canon: PathBuf,
    worktree_canon: PathBuf,
    other_canon: PathBuf,
}

impl Scenario {
    fn new() -> Self {
        let project = TempDir::new().unwrap();
        let worktree = TempDir::new().unwrap();
        let other = TempDir::new().unwrap();
        let data_root = TempDir::new().unwrap();
        let project_canon = project.path().canonical().unwrap();
        let worktree_canon = worktree.path().canonical().unwrap();
        let other_canon = other.path().canonical().unwrap();
        Self {
            project,
            worktree,
            other,
            data_root,
            project_canon,
            worktree_canon,
            other_canon,
        }
    }

    fn data_dir(&self) -> PathBuf {
        self.data_root.path().join("data")
    }

    /// Seed a per-dir workspace file for `root` carrying `label`, the
    /// way a prior session would have left one on disk. This is the
    /// session registry now — discovery picks it up at boot.
    fn place_workspace(&self, root: &Path, label: &str) {
        let ws_dir = self.data_dir().join("workspaces");
        std::fs::create_dir_all(&ws_dir).unwrap();
        let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
        let mut ws = fresh::workspace::Workspace::new(canonical.clone());
        ws.label = Some(label.to_string());
        let filename = format!(
            "{}.json",
            fresh::workspace::encode_path_for_filename(&canonical)
        );
        std::fs::write(
            ws_dir.join(filename),
            serde_json::to_vec_pretty(&ws).unwrap(),
        )
        .unwrap();
    }

    /// Like [`Self::place_workspace`], stamped as last focused at `at` — the
    /// stamp `open_last_workspace` reopens the newest of.
    fn place_focused_workspace(&self, root: &Path, label: &str, at: u64) {
        let ws_dir = self.data_dir().join("workspaces");
        std::fs::create_dir_all(&ws_dir).unwrap();
        let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
        let mut ws = fresh::workspace::Workspace::new(canonical.clone());
        ws.label = Some(label.to_string());
        ws.last_focused_at = Some(at);
        let filename = format!(
            "{}.json",
            fresh::workspace::encode_path_for_filename(&canonical)
        );
        std::fs::write(
            ws_dir.join(filename),
            serde_json::to_vec_pretty(&ws).unwrap(),
        )
        .unwrap();
    }

    /// Seed an id-keyed **co-tenant** workspace file
    /// (`<encoded-root>.<stable_id>.json`) — the way a workspace extracted
    /// into its own window over the same project persists. Several may share
    /// one root.
    fn place_co_tenant(&self, root: &Path, stable_id: &str, label: &str) {
        let ws_dir = self.data_dir().join("workspaces");
        std::fs::create_dir_all(&ws_dir).unwrap();
        let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
        let mut ws = fresh::workspace::Workspace::new(canonical.clone());
        ws.label = Some(label.to_string());
        ws.stable_id = Some(fresh_core::WindowId::from_string(stable_id));
        let filename = format!(
            "{}.{}.json",
            fresh::workspace::encode_path_for_filename(&canonical),
            stable_id
        );
        std::fs::write(
            ws_dir.join(filename),
            serde_json::to_vec_pretty(&ws).unwrap(),
        )
        .unwrap();
    }

    /// Seed a per-dir workspace file for a **remote (SSH)** session — one whose
    /// persisted `authority_spec` is a `RemoteAgent`, as a prior connected SSH
    /// session would have left on disk. At boot these must come back as
    /// authority-less dormant descriptors, never placeholder-authority windows.
    fn place_remote_workspace(&self, root: &Path, label: &str) {
        let ws_dir = self.data_dir().join("workspaces");
        std::fs::create_dir_all(&ws_dir).unwrap();
        let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
        let mut ws = fresh::workspace::Workspace::new(canonical.clone());
        ws.label = Some(label.to_string());
        ws.authority_spec = fresh::services::authority::SessionAuthoritySpec::RemoteAgent(
            fresh::services::authority::RemoteAgentSpec {
                transport: fresh::services::authority::RemoteTransportSpec::Ssh {
                    user: Some("root".to_string()),
                    host: "example.com".to_string(),
                    port: Some(2222),
                    identity_file: None,
                    remote_path: Some(canonical.to_string_lossy().into_owned()),
                    extra_args: Vec::new(),
                },
                base_env: Vec::new(),
                window: true,
                label: Some(label.to_string()),
                command: None,
                adopt_window: None,
            },
        );
        let filename = format!(
            "{}.json",
            fresh::workspace::encode_path_for_filename(&canonical)
        );
        std::fs::write(
            ws_dir.join(filename),
            serde_json::to_vec_pretty(&ws).unwrap(),
        )
        .unwrap();
    }

    /// Construct the editor exactly as a `fresh <project>` launch would
    /// (read persistence, discover sessions, pick the foreground window,
    /// build the windows map), then list the workspaces the way the
    /// Orchestrator dock does — which reads the rest of the registry.
    fn bring_up(&self) -> fresh::app::Editor {
        self.bring_up_in(&self.project_canon)
    }

    /// Like [`Self::bring_up`] but launches with an explicit cwd.
    fn bring_up_in(&self, cwd: &Path) -> fresh::app::Editor {
        let mut editor = self.boot_in(cwd);
        editor.ensure_all_workspaces_loaded();
        editor
    }

    /// The editor as construction leaves it, before anything has listed the
    /// workspaces.
    fn boot_in(&self, cwd: &Path) -> fresh::app::Editor {
        self.boot_with(cwd, false)
    }

    /// [`Self::boot_in`] as a bare `fresh` with Auto Attach on boots.
    fn boot_orchestrator_in(&self, cwd: &Path) -> fresh::app::Editor {
        self.boot_with(cwd, true)
    }

    fn boot_with(&self, cwd: &Path, orchestrator_mode: bool) -> fresh::app::Editor {
        let dir_context = DirectoryContext::for_testing(self.data_root.path());
        let filesystem: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(StdFileSystem);
        let config = Config {
            check_for_updates: false,
            ..Config::default()
        };
        fresh::app::Editor::for_test(
            config,
            80,
            24,
            Some(cwd.to_path_buf()),
            fresh::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            fresh::view::color_support::ColorCapability::TrueColor,
            filesystem,
            None,
            None,
            false,
            false,
            orchestrator_mode,
        )
        .unwrap()
    }
}

/// Enumerate the roots of every window the editor built, sorted, for
/// stable assertions.
fn window_roots(editor: &fresh::app::Editor) -> Vec<PathBuf> {
    let mut roots: Vec<PathBuf> = editor
        .window_ids_sorted()
        .into_iter()
        .filter_map(|id| editor.session(id))
        .map(|w| w.root.clone())
        .collect();
    roots.sort();
    roots
}

// ---------------------------------------------------------------------------
// Branch A: no persisted state at all.
// ---------------------------------------------------------------------------
#[test]
fn no_persistence_boots_clean_base_at_cwd() {
    let s = Scenario::new();
    let editor = s.bring_up();

    assert_eq!(
        editor.active_window().root,
        s.project_canon,
        "with no sessions the foreground window is a clean base at the launch cwd"
    );
    assert_eq!(editor.working_dir(), s.project_canon.as_path());
    assert_eq!(editor.session_count(), 1, "only the base window exists");
    assert_eq!(editor.session_name(), None);
}

// ---------------------------------------------------------------------------
// A persisted remote (SSH) session must NOT be rebuilt as a window at boot:
// a window always owns its session's real authority, and a remote backend
// doesn't exist until it connects. Building one now would require a dummy
// local-placeholder authority (the old "shell"), which silently ran restored
// terminals on the local host. So remote sessions come back as authority-less
// dormant descriptors (promoted to a real window on dive, after connect), and
// no window is ever created for them at boot. Local sessions keep their
// (correct) local windows.
// ---------------------------------------------------------------------------
#[test]
fn remote_session_does_not_boot_as_a_placeholder_window() {
    let s = Scenario::new();
    s.place_workspace(&s.other_canon, "local-other");
    s.place_remote_workspace(&s.worktree_canon, "ssh-remote");
    let editor = s.bring_up(); // launches at the (local) project dir

    let roots = window_roots(&editor);
    assert!(
        !roots.contains(&s.worktree_canon),
        "remote session must not be built as a window at boot (no placeholder \
         authority); window roots were {roots:?}"
    );
    assert!(
        roots.contains(&s.project_canon),
        "the launched project still gets its window"
    );
    assert!(
        roots.contains(&s.other_canon),
        "a local background session still gets its (correct local) window"
    );
    assert_eq!(
        editor.session_count(),
        2,
        "only the two local sessions are windows; the remote one is dormant"
    );
}

// ---------------------------------------------------------------------------
// Branch B: a session exists for the cwd. Launching there reopens it.
// ---------------------------------------------------------------------------
#[test]
fn session_for_cwd_reopens_at_cwd() {
    let s = Scenario::new();
    s.place_workspace(&s.project_canon, "project");
    let editor = s.bring_up();

    assert_eq!(
        editor.active_window().root,
        s.project_canon,
        "the session rooted at the cwd is foregrounded"
    );
    assert_eq!(editor.session_count(), 1);
}

// ---------------------------------------------------------------------------
// Branch C: a worktree session (root != cwd) exists alongside the cwd
// session. SPEC: passing the project dir foregrounds the project window,
// never the worktree session, which survives as an inactive shell.
// ---------------------------------------------------------------------------
#[test]
fn worktree_session_does_not_hijack_plain_launch() {
    let s = Scenario::new();
    s.place_workspace(&s.project_canon, "project");
    s.place_workspace(&s.worktree_canon, "worktree");
    let editor = s.bring_up();

    assert_eq!(
        editor.active_window().root,
        s.project_canon,
        "the project-rooted window is foreground, not the worktree session"
    );
    assert_eq!(
        editor.working_dir(),
        s.project_canon.as_path(),
        "working_dir matches the foreground window's root"
    );
    let roots = window_roots(&editor);
    assert!(
        roots.contains(&s.worktree_canon),
        "the worktree session survives as an inactive shell"
    );
    assert!(roots.contains(&s.project_canon));
}

// ---------------------------------------------------------------------------
// Branch C-converse: launching directly IN the worktree dir foregrounds
// that worktree's session (root == cwd), restoring its label — not a
// fresh clean base.
// ---------------------------------------------------------------------------
#[test]
fn launching_in_a_worktree_foregrounds_that_session() {
    let s = Scenario::new();
    s.place_workspace(&s.project_canon, "project");
    s.place_workspace(&s.worktree_canon, "the-worktree-session");
    let editor = s.bring_up_in(&s.worktree_canon);

    assert_eq!(
        editor.active_window().root,
        s.worktree_canon,
        "launching in the worktree foregrounds a window rooted there"
    );
    assert_eq!(
        editor.active_window().label,
        "the-worktree-session",
        "the persisted session's label is restored, proving it's that session"
    );
    assert_eq!(editor.working_dir(), s.worktree_canon.as_path());
}

// ---------------------------------------------------------------------------
// Branch D: a session exists only for an unrelated directory. Launching
// in our cwd boots a clean base at the cwd (no cross-project bleed) AND
// preserves the unrelated session as an inactive shell.
// ---------------------------------------------------------------------------
#[test]
fn cross_project_only_boots_clean_base_and_preserves_other() {
    let s = Scenario::new();
    s.place_workspace(&s.other_canon, "other");
    let editor = s.bring_up();

    assert_eq!(
        editor.active_window().root,
        s.project_canon,
        "no session belongs to the cwd, so a clean base is booted (no cross-project bleed)"
    );
    assert_eq!(
        editor.session_count(),
        2,
        "the unrelated directory's session is preserved (no id-collision drop)"
    );
    assert!(
        window_roots(&editor).contains(&s.other_canon),
        "the unrelated directory's session survives as an inactive shell"
    );
}

// ---------------------------------------------------------------------------
// Branch E: a session whose directory no longer exists is garbage-
// collected — it must not be surfaced as a window. (The workspace cache
// accumulates an entry for every dir ever opened; dead ones are pruned.)
// ---------------------------------------------------------------------------
#[test]
fn stale_session_for_deleted_dir_is_gced() {
    let s = Scenario::new();
    // A session for a dir that we delete before bring-up.
    let gone = TempDir::new().unwrap();
    let gone_canon = gone.path().canonical().unwrap();
    s.place_workspace(&gone_canon, "gone");
    s.place_workspace(&s.other_canon, "other");
    drop(gone); // remove the directory from disk

    let editor = s.bring_up();
    let roots = window_roots(&editor);
    assert!(
        !roots.contains(&gone_canon),
        "a session whose directory is gone is GC'd, not surfaced: {roots:?}"
    );
    assert!(
        roots.contains(&s.other_canon),
        "the surviving directory's session is kept"
    );
}

// ---------------------------------------------------------------------------
// Branch F: restore disabled. Even with a cwd session present,
// `restore_previous_session = false` still picks the foreground window
// (phase B) but skips the workspace-content restore (phase C).
// ---------------------------------------------------------------------------
#[test]
fn restore_previous_session_false_still_picks_window_but_skips_workspace() {
    let s = Scenario::new();
    s.place_workspace(&s.project_canon, "project");

    let dir_context = DirectoryContext::for_testing(s.data_root.path());
    let filesystem: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
        Arc::new(StdFileSystem);
    let mut config = Config {
        check_for_updates: false,
        ..Config::default()
    };
    config.editor.restore_previous_session = false;

    let editor = fresh::app::Editor::for_test(
        config,
        80,
        24,
        Some(s.project_canon.clone()),
        fresh::workspace_server::editor_client::start_server(&dir_context.data_dir),
        dir_context,
        fresh::view::color_support::ColorCapability::TrueColor,
        filesystem,
        None,
        None,
        false,
        false,
        false,
    )
    .unwrap();

    assert_eq!(editor.active_window().root, s.project_canon);
}

// ---------------------------------------------------------------------------
// Co-tenant workspaces: several sessions may share one root (a tab extracted
// into its own window over the same project).
// ---------------------------------------------------------------------------

/// Two co-tenant workspace files at one root come back as two distinct
/// windows sharing that root, each carrying its own durable identity — the
/// old one-session-per-directory dedup no longer collapses them.
#[test]
fn discovery_surfaces_co_tenant_workspaces_sharing_a_root() {
    let s = Scenario::new();
    s.place_co_tenant(&s.other_canon, "ws-a", "other");
    s.place_co_tenant(&s.other_canon, "ws-b", "other (2)");

    let editor = s.bring_up();

    // Both co-tenants surface as windows rooted at `other`.
    let at_other = window_roots(&editor)
        .into_iter()
        .filter(|r| *r == s.other_canon)
        .count();
    assert_eq!(
        at_other, 2,
        "both co-tenant workspaces on one root must surface as distinct windows"
    );

    // Each carries its own durable identity.
    let ids: std::collections::BTreeSet<String> = editor
        .window_ids_sorted()
        .into_iter()
        .filter_map(|id| editor.session(id))
        .filter(|w| w.root == s.other_canon)
        .map(|w| w.id.to_string())
        .collect();
    assert_eq!(
        ids,
        ["ws-a".to_string(), "ws-b".to_string()]
            .into_iter()
            .collect(),
        "co-tenant windows must keep their own stable ids"
    );
}

/// Boot reads only the launch directory's workspaces; the rest of the
/// registry stays on disk until something lists it, and is then added
/// without disturbing the windows already built.
#[test]
fn boot_reads_only_the_launch_dirs_workspaces_until_they_are_listed() {
    let s = Scenario::new();
    s.place_workspace(&s.project_canon, "project");
    s.place_workspace(&s.other_canon, "other");

    let mut editor = s.boot_in(&s.project_canon);
    assert_eq!(
        window_roots(&editor),
        vec![s.project_canon.clone()],
        "boot builds only the launch directory's window"
    );

    let active = editor.active_window_id();
    editor.ensure_all_workspaces_loaded();
    let mut expected = vec![s.project_canon.clone(), s.other_canon.clone()];
    expected.sort();
    assert_eq!(
        window_roots(&editor),
        expected,
        "listing the workspaces reads the rest of the registry"
    );
    assert_eq!(
        editor.active_window_id(),
        active,
        "loading the registry does not switch windows"
    );

    // Idempotent: a second listing adds nothing.
    editor.ensure_all_workspaces_loaded();
    assert_eq!(window_roots(&editor), expected);
}

/// Orchestrator mode opens the launch directory's workspace, like any other
/// launch, even when another one was used more recently; and boot reads only
/// that directory's, so a bare `fresh` does not get slower with every
/// workspace saved. The rest are added when something lists them.
#[test]
fn orchestrator_boot_opens_the_launch_dir_workspace() {
    let s = Scenario::new();
    s.place_focused_workspace(&s.project_canon, "project", 100);
    s.place_focused_workspace(&s.worktree_canon, "worktree", 200);
    s.place_focused_workspace(&s.other_canon, "other", 300);

    let mut editor = s.boot_orchestrator_in(&s.project_canon);
    assert_eq!(
        window_roots(&editor),
        vec![s.project_canon.clone()],
        "boot builds the launch directory's workspace, nothing else"
    );
    let active = editor.active_window_id();
    assert_eq!(
        editor.session(active.clone()).map(|w| w.root.clone()),
        Some(s.project_canon.clone()),
        "a bare `fresh` opens the directory it was typed in"
    );

    editor.ensure_all_workspaces_loaded();
    let mut all = vec![
        s.project_canon.clone(),
        s.worktree_canon.clone(),
        s.other_canon.clone(),
    ];
    all.sort();
    assert_eq!(
        window_roots(&editor),
        all,
        "listing the workspaces adds the rest"
    );
    assert_eq!(
        editor.active_window_id(),
        active,
        "loading the registry does not switch windows"
    );
}

/// `open_last_workspace` sends a bare `fresh` to the workspace focused most
/// recently, wherever it is. With none stamped there is nowhere to go, and
/// the launch stays in the current directory.
#[test]
fn the_last_used_workspace_is_the_most_recently_focused() {
    let s = Scenario::new();
    let dir_context = DirectoryContext::for_testing(s.data_root.path());
    // What a launch reads, through the program's workspace server.
    let last_used = || {
        fresh::workspace_server::editor_client::start_server(&dir_context.data_dir)
            .last_used_root()
    };
    assert_eq!(last_used(), None, "a first run has none");

    s.place_workspace(&s.project_canon, "project");
    assert_eq!(last_used(), None, "a workspace never stamped was not used last");

    s.place_focused_workspace(&s.project_canon, "project", 100);
    s.place_focused_workspace(&s.other_canon, "other", 300);
    s.place_focused_workspace(&s.worktree_canon, "worktree", 200);
    assert_eq!(last_used(), Some(s.other_canon.clone()));
}
