//! Issue #3854: with "Show Gitignored Files" on, Quick Open (Ctrl+P) showed
//! nothing but the contents of one big gitignored directory.
//!
//! `git ls-files --cached --others` prints untracked (and, without
//! `--exclude-standard`, ignored) files *before* the tracked ones. With an
//! empty query the finder shows the first rows of the listing as is, so a
//! gitignored backup folder took every row and none of the project's own
//! files could be reached without typing.

use crate::common::git_test_helper::git_command;
use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use std::fs;

fn git(root: &std::path::Path, args: &[&str]) {
    let out = git_command(root).args(args).output().expect("run git");
    assert!(
        out.status.success(),
        "git {args:?} failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn test_quick_open_lists_tracked_files_before_gitignored_dir_issue_3854() {
    let mut config = Config::default();
    config.file_explorer.show_gitignored = true;

    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 30, config).unwrap();
    let root = harness.project_dir().unwrap();

    git(&root, &["init", "-q"]);
    fs::write(root.join(".gitignore"), "app.backup-*/\n").unwrap();
    fs::write(root.join("README.md"), "readme").unwrap();
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(root.join("src/main.rs"), "fn main() {}").unwrap();
    git(&root, &["add", ".gitignore", "README.md", "src/main.rs"]);

    // A gitignored directory with more files than the finder shows at once.
    let backup = root.join("app.backup-1/locales");
    fs::create_dir_all(&backup).unwrap();
    for i in 0..300 {
        fs::write(backup.join(format!("l{i:03}.pak")), "x").unwrap();
    }

    // Ctrl+P opens in command mode; Backspace drops the ">" for file mode.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();

    // Wait for the listing to land, whichever rows it puts first.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("README.md") || s.contains("app.backup-1/")
        })
        .expect("Quick Open should list files");

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("README.md") && screen.contains("src/main.rs"),
        "the project's tracked files must not be crowded out by a gitignored \
         directory.\nScreen:\n{screen}"
    );
}
