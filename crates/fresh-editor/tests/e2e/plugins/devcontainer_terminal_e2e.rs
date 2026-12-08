//! The integrated terminal after a dev-container attach, against the fake
//! CLI (`src/bin/fake_devcontainer.rs`), on every platform.
//!
//! The attach suites never open a terminal, so nothing covered the step
//! users report broken on Windows: the container is attached, and the shell
//! does not open.
//!
//! The fake is on the editor process's `PATH` only (the harness prepends its
//! directory), as `docker` is when a shell profile or dev shell puts it
//! there. The attach finds it that way; the terminal must too. On Windows
//! portable-pty rebuilds a child's environment from the registry, so the
//! terminal either fails ("File not found") or, on a machine with Docker
//! installed, runs some other `docker` — which is why the assertion is that
//! *the fake* received the terminal's `exec`, not only that a terminal opened.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::time::Duration;

fn set_up_workspace() -> (tempfile::TempDir, std::path::PathBuf) {
    fresh::i18n::set_locale("en");
    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonicalize().unwrap();
    let dc = workspace.join(".devcontainer");
    fs::create_dir_all(&dc).unwrap();
    fs::write(
        dc.join("devcontainer.json"),
        r#"{ "name": "terminal-e2e", "image": "mcr.microsoft.com/devcontainers/base:ubuntu", "remoteUser": "vscode" }"#,
    )
    .unwrap();
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    (temp, workspace)
}

/// The terminal's `docker exec … bash -l` lines the fake recorded.
fn terminal_execs(harness: &EditorTestHarness) -> Vec<String> {
    let state = harness.fake_devcontainer_state().unwrap();
    fs::read_to_string(state.join("exec_history"))
        .unwrap_or_default()
        .lines()
        .filter(|l| l.ends_with("\tbash -l"))
        .map(str::to_string)
        .collect()
}

#[test]
fn terminal_after_attach_runs_the_docker_the_attach_used() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace)
            .with_fake_devcontainer(),
    )
    .unwrap();
    harness.tick_and_render().unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container: terminal-e2e"))
        .unwrap();
    harness.editor().fire_plugins_loaded_hook();
    harness
        .wait_until(|h| h.screen_to_string().contains("Reopen in Container"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.editor()
                .authority()
                .display_label
                .starts_with("Container:")
        })
        .unwrap();
    assert!(terminal_execs(&harness).is_empty());

    harness.editor_mut().open_terminal();
    harness.tick_and_render().unwrap();
    let opened = harness.editor().is_terminal_mode();
    // The fake records the exec before running anything; the wait covers
    // process start-up on a loaded runner (a ConPTY on Windows). Nothing
    // here depends on the shell itself.
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    while terminal_execs(&harness).is_empty() && std::time::Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(50));
        harness.tick_and_render().unwrap();
    }
    let execs = terminal_execs(&harness);
    assert!(
        opened && !execs.is_empty(),
        "the terminal must run the `docker` the attach ran (the fake, on this \
         process's PATH). terminal opened: {opened}; terminal execs the fake \
         saw: {execs:?}\nScreen:\n{}",
        harness.screen_to_string()
    );
}
