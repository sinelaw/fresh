//! Dev-container flows against the *real* `devcontainer` CLI and a real
//! Docker daemon — not the fake (`src/bin/fake_devcontainer.rs`).
//!
//! Opt-in: ignored by default, and does nothing unless
//! `FRESH_REAL_DEVCONTAINER=1` (run with `--include-ignored`). It needs a
//! `devcontainer` and a `docker` on `PATH` that can build and run Linux
//! containers, and an image `debian:bookworm-slim` the daemon can resolve.
//!
//! Its purpose is the Windows host, which CI only ever covers with the fake:
//! `scripts/wine-devcontainer/` runs this test's Windows build under Wine,
//! with npm's `devcontainer.cmd`, the Windows `docker.exe` and a Linux
//! `dockerd`. It runs the same way on a real Windows or Linux machine.
//!
//! Covers the two flows users report broken there:
//!   1. attach, then open the integrated terminal and run a command in the
//!      container's shell;
//!   2. edit the Dockerfile, `Dev Container: Rebuild`, and check the new
//!      container runs the rebuilt image.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

fn enabled() -> bool {
    std::env::var("FRESH_REAL_DEVCONTAINER").as_deref() == Ok("1")
}

/// A real build under Wine takes minutes, past `wait_until`'s 120s bound.
const REAL_DEADLINE: Duration = Duration::from_secs(600);

fn wait_long<F>(harness: &mut EditorTestHarness, what: &str, mut cond: F)
where
    F: FnMut(&EditorTestHarness) -> bool,
{
    let start = Instant::now();
    let mut last_dump = start;
    loop {
        harness.tick_and_render().unwrap();
        if cond(harness) {
            eprintln!(
                "[real-dc] {what}: ok after {:.1}s",
                start.elapsed().as_secs_f64()
            );
            return;
        }
        if last_dump.elapsed() >= Duration::from_secs(30) {
            eprintln!(
                "[real-dc] still waiting for {what} after {:.0}s. Screen:\n{}",
                start.elapsed().as_secs_f64(),
                harness.screen_to_string()
            );
            last_dump = Instant::now();
        }
        if start.elapsed() >= REAL_DEADLINE {
            panic!(
                "[real-dc] gave up waiting for {what}. Authority: {:?}\nScreen:\n{}",
                harness.editor().authority().programs().display_label,
                harness.screen_to_string()
            );
        }
        std::thread::sleep(Duration::from_millis(100));
        harness.advance_time(Duration::from_millis(100));
    }
}

fn write_dockerfile(workspace: &Path, marker: &str) {
    fs::write(
        workspace.join(".devcontainer").join("Dockerfile"),
        format!("FROM debian:bookworm-slim\nRUN echo \"{marker}\" > /marker\n"),
    )
    .unwrap();
}

fn set_up_workspace() -> (tempfile::TempDir, PathBuf) {
    fresh::i18n::set_locale("en");
    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonicalize().unwrap();
    let dc = workspace.join(".devcontainer");
    fs::create_dir_all(&dc).unwrap();
    fs::write(
        dc.join("devcontainer.json"),
        r#"{ "name": "real-cli", "build": { "dockerfile": "Dockerfile" } }"#,
    )
    .unwrap();
    write_dockerfile(&workspace, "marker-v1");
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    (temp, workspace)
}

fn container_label(h: &EditorTestHarness) -> Option<String> {
    let label = &h.editor().authority().programs().display_label;
    label.starts_with("Container:").then(|| label.clone())
}

/// Open a terminal, run `cat /marker` in it, and wait for `expect`.
/// Returns the screen at that point.
fn run_in_terminal(harness: &mut EditorTestHarness, expect: &str) -> String {
    harness.editor_mut().open_terminal();
    harness.tick_and_render().unwrap();
    assert!(
        harness.editor().is_terminal_mode(),
        "no terminal after open_terminal. Screen:\n{}",
        harness.screen_to_string()
    );
    // Give `docker exec -it … bash -l` time to start before typing.
    let start = Instant::now();
    while start.elapsed() < Duration::from_secs(5) {
        harness.tick_and_render().unwrap();
        std::thread::sleep(Duration::from_millis(100));
        harness.advance_time(Duration::from_millis(100));
    }
    eprintln!(
        "[real-dc] terminal before typing:\n{}",
        harness.screen_to_string()
    );
    harness
        .editor_mut()
        .active_window_mut()
        .send_terminal_input(b"echo SHELL-OK-$((40+2)); cat /marker\r");
    wait_long(harness, &format!("terminal shows {expect}"), |h| {
        let s = h.screen_to_string();
        s.contains("SHELL-OK-42") && s.contains(expect)
    });
    harness.screen_to_string()
}

#[test]
#[ignore = "needs a real devcontainer CLI and Docker: FRESH_REAL_DEVCONTAINER=1, --include-ignored"]
fn real_cli_attach_terminal_and_rebuild() {
    if !enabled() {
        eprintln!("skipping: set FRESH_REAL_DEVCONTAINER=1 to run against the real CLI");
        return;
    }
    let (_temp, workspace) = set_up_workspace();
    eprintln!("[real-dc] workspace: {}", workspace.display());
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new().with_working_dir(workspace.clone()),
    )
    .unwrap();
    harness.tick_and_render().unwrap();

    // 1. Attach through the popup, as a user does.
    wait_long(&mut harness, "config detected", |h| {
        let s = h.screen_to_string();
        s.contains(" features, ") && s.contains(" ports")
    });
    harness.editor().fire_plugins_loaded_hook();
    wait_long(&mut harness, "Reopen popup", |h| {
        let s = h.screen_to_string();
        s.contains("Dev Container Detected") && s.contains("Reopen in Container")
    });
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    wait_long(&mut harness, "container authority", |h| {
        container_label(h).is_some()
    });
    let first = container_label(&harness).unwrap();
    eprintln!("[real-dc] attached: {first}");

    // 2. The shell in the container.
    run_in_terminal(&mut harness, "marker-v1");

    // 3. Rebuild with a changed Dockerfile.
    write_dockerfile(&workspace, "marker-v2");
    harness
        .editor_mut()
        .handle_terminal_key(KeyCode::Char(']'), KeyModifiers::CONTROL);
    assert!(
        !harness.editor().is_terminal_mode(),
        "Ctrl+] leaves terminal mode"
    );
    harness
        .run_palette_command("Dev Container: Rebuild")
        .unwrap();
    wait_long(&mut harness, "a new container after Rebuild", |h| {
        container_label(h).is_some_and(|l| l != first)
    });
    eprintln!("[real-dc] rebuilt: {:?}", container_label(&harness));
    run_in_terminal(&mut harness, "marker-v2");
}
