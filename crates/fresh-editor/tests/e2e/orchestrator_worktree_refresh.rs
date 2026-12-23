//! The dock's on-disk worktree rows follow git while the dock stays open
//! (discussion #3621: "the Orchestrator panel often keeps showing old
//! worktrees long after they are gone").
//!
//! Discovery used to run only when the dock opened, so a dock left open
//! kept listing removed worktrees and never showed new ones; and a worktree
//! deleted with `rm -rf` stayed listed even across reopens, because git keeps
//! reporting it (as `prunable`) until `git worktree prune`. These drive the
//! real plugin and assert on the rendered dock.

use crate::common::fixtures::remove_dir_all_when_free;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, PluginConfig};
use std::fs;
use std::path::{Path, PathBuf};

fn git(dir: &Path, args: &[&str]) {
    let ok = std::process::Command::new("git")
        .args(["-c", "user.email=t@t", "-c", "user.name=t"])
        .args(args)
        .current_dir(dir)
        .status()
        .unwrap()
        .success();
    assert!(ok, "git {args:?} failed");
}

/// A committed git project with the orchestrator plugin installed. Linked
/// worktrees go next to it, as `<tmp>/wt-<name>` on branch `<name>-wt`.
fn setup_project() -> (tempfile::TempDir, PathBuf) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("proj");
    fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");
    fs::write(root.join("readme.txt"), "hello\n").unwrap();
    git(&root, &["init", "-q"]);
    git(&root, &["add", "."]);
    git(&root, &["commit", "-qm", "init"]);
    (temp_dir, root)
}

fn add_worktree(root: &Path, name: &str) {
    git(
        root,
        &[
            "worktree",
            "add",
            "-q",
            &format!("../wt-{name}"),
            "-b",
            &format!("{name}-wt"),
        ],
    );
}

/// The dock opens with "all worktrees" on, so discovered rows are listed,
/// re-scanning every `refresh_secs` (0 = never).
fn config(refresh_secs: u64) -> Config {
    let mut config = Config::default();
    config.plugins.insert(
        "orchestrator".to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings: serde_json::json!({
                "show_all_worktrees": true,
                "worktree_refresh_seconds": refresh_secs,
            }),
        },
    );
    config
}

fn open_dock(h: &mut EditorTestHarness) {
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text("Orchestrator: Toggle Dock").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Toggle Dock"))
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("+ New") && h.editor().is_dock_focused())
        .unwrap();
}

fn pos_of(h: &EditorTestHarness, needle: &str) -> (u16, u16) {
    let screen = h.screen_to_string();
    screen
        .lines()
        .enumerate()
        .find_map(|(r, l)| {
            l.find(needle)
                .map(|b| (l[..b].chars().count() as u16, r as u16))
        })
        .unwrap_or_else(|| panic!("screen missing '{needle}':\n{screen}"))
}

fn shows(h: &EditorTestHarness, needle: &str) -> bool {
    h.screen_to_string().contains(needle)
}

/// With the dock left open, a worktree removed outside the editor drops out
/// of the list and a new one appears — no toggling the dock.
#[test]
fn open_dock_rescans_worktrees_periodically() {
    let (_tmp, root) = setup_project();
    add_worktree(&root, "alpha");
    add_worktree(&root, "beta");
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 32, config(1), root.clone()).unwrap();
    h.render().unwrap();
    open_dock(&mut h);
    h.wait_until(|h| shows(h, "alpha-wt") && shows(h, "beta-wt"))
        .unwrap();

    git(&root, &["worktree", "remove", "../wt-beta"]);
    add_worktree(&root, "gamma");

    h.wait_until(|h| shows(h, "gamma-wt") && !shows(h, "beta-wt"))
        .unwrap();
    assert!(shows(&h, "alpha-wt"), "{}", h.screen_to_string());
}

/// Refresh in a row's right-click menu re-scans the worktrees (it used to
/// exist only on the external sessions group, and re-listed only those).
/// A worktree whose directory was deleted without `git worktree remove` —
/// which git still lists, as prunable — goes too.
#[test]
fn context_menu_refresh_rescans_worktrees_and_drops_prunable() {
    let (_tmp, root) = setup_project();
    add_worktree(&root, "alpha");
    add_worktree(&root, "delta");
    // Periodic re-scan off: only the menu can bring the list up to date.
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 32, config(0), root.clone()).unwrap();
    h.render().unwrap();
    open_dock(&mut h);
    h.wait_until(|h| shows(h, "alpha-wt") && shows(h, "delta-wt"))
        .unwrap();

    // (When the editor's probes of it are done: see the helper.)
    remove_dir_all_when_free(&root.parent().unwrap().join("wt-delta"));
    add_worktree(&root, "gamma");

    let (col, row) = pos_of(&h, "alpha-wt");
    h.mouse_right_click(col + 2, row).unwrap();
    h.wait_until(|h| shows(h, "Refresh")).unwrap();
    let (col, row) = pos_of(&h, "Refresh");
    h.mouse_click(col + 1, row).unwrap();

    h.wait_until(|h| shows(h, "gamma-wt") && !shows(h, "delta-wt"))
        .unwrap();
    assert!(shows(&h, "alpha-wt"), "{}", h.screen_to_string());
}

/// The scan runs each session's git on that session's own window, under
/// its Workspace Trust, not on whichever window is in front. A repository
/// opened in a window nobody trusted is not scanned on a trusted window's
/// say-so: its worktree is not listed, while the trusted one's is. (Run on
/// the window in front, both were listed: git ran in the untrusted
/// repository, which Restricted refuses.)
#[test]
fn worktree_scan_runs_under_each_sessions_own_trust() {
    let (tmp, root) = setup_project();
    add_worktree(&root, "alpha");
    // A second repository, with a worktree of its own, in a window whose
    // folder nobody has trusted.
    let other = tmp.path().join("other");
    fs::create_dir(&other).unwrap();
    fs::write(other.join("readme.txt"), "other\n").unwrap();
    git(&other, &["init", "-q"]);
    git(&other, &["add", "."]);
    git(&other, &["commit", "-qm", "init"]);
    git(
        &other,
        &["worktree", "add", "-q", "../wt-hidden", "-b", "hidden-wt"],
    );
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 32, config(1), root.clone()).unwrap();
    let launch = h.editor().active_window().label.clone();
    h.editor_mut()
        .create_window_at(other.clone(), "other".to_string());
    h.render().unwrap();
    // The trusted launch window is the one in front for the whole scan.
    assert_eq!(h.editor().active_window().label, launch);
    open_dock(&mut h);
    h.wait_until(|h| shows(h, "alpha-wt")).unwrap();
    // A few more scans, each with the trusted window in front.
    for _ in 0..3 {
        h.advance_time(std::time::Duration::from_secs(2));
        h.tick_and_render().unwrap();
        h.wait_until_stable(|_| true).unwrap();
    }
    assert_eq!(h.editor().active_window().label, launch);
    assert!(shows(&h, "alpha-wt"), "{}", h.screen_to_string());
    assert!(
        !shows(&h, "hidden-wt"),
        "the untrusted repository's worktree was scanned:\n{}",
        h.screen_to_string()
    );
}
