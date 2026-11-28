//! The host side of the dev-container attach works on every OS,
//! Windows included (#3876).
//!
//! Before `devcontainer up` the plugin runs the config's
//! `initializeCommand` on the host and makes
//! `<workspace>/.fresh-cache/devcontainer-logs/` for the build log; then
//! it runs `up` with its stderr going to that log. On Windows all three
//! steps leaned on POSIX tools: `sh -c` for the command string,
//! `mkdir -p` for the folder (a `cmd.exe` builtin there, so the spawn
//! failed with "program not found"), and `sh -c '... 2> log'` for `up`.
//!
//! The in-tree fake CLI that `devcontainer_attach_e2e` uses is a bash
//! script, so those tests are Unix-only and never saw this. This test
//! runs on every OS: it puts a few-line fake `devcontainer` on `$PATH`
//! (a `.cmd` on Windows, which is the npm shim's name the plugin probes
//! for there), one that answers `--version` and fails `up` with a
//! message on stderr. By the time the "attach failed" popup shows, the
//! `initializeCommand` must have run in the workspace, the build-log
//! folder must exist, and the log must hold the CLI's error.

#![cfg(feature = "plugins")]

use crate::common::global_state::pin_path_with_dir_first;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::path::Path;

/// A fake `devcontainer` CLI: `--version` succeeds (so the plugin's
/// probe finds it), anything else fails with a message on stderr.
#[cfg(unix)]
fn write_fake_devcontainer(bin: &Path) {
    use std::os::unix::fs::PermissionsExt;
    let path = bin.join("devcontainer");
    fs::write(
        &path,
        "#!/bin/sh\n\
         if [ \"$1\" = \"--version\" ]; then echo 0.0.0-fake; exit 0; fi\n\
         echo 'error: fake devcontainer does not build' >&2\n\
         exit 1\n",
    )
    .unwrap();
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
}

#[cfg(windows)]
fn write_fake_devcontainer(bin: &Path) {
    fs::write(
        bin.join("devcontainer.cmd"),
        "@echo off\r\n\
         if \"%~1\"==\"--version\" (\r\n\
         echo 0.0.0-fake\r\n\
         exit /b 0\r\n\
         )\r\n\
         echo error: fake devcontainer does not build 1>&2\r\n\
         exit /b 1\r\n",
    )
    .unwrap();
}

/// Tick until `cond` holds, or panic with the screen after ~10s.
fn bounded_wait<F>(harness: &mut EditorTestHarness, what: &str, mut cond: F)
where
    F: FnMut(&EditorTestHarness) -> bool,
{
    for _ in 0..200 {
        harness.tick_and_render().unwrap();
        if cond(harness) {
            return;
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
        harness.advance_time(std::time::Duration::from_millis(50));
    }
    panic!(
        "timed out waiting for {what}.\nScreen:\n{}",
        harness.screen_to_string()
    );
}

#[test]
fn attach_runs_host_steps_and_logs_cli_errors_on_every_os() {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    // Canonicalized on purpose: on Windows this gives the verbatim
    // `\\?\C:\...` form, which is what a real session's cwd looks like
    // (the path in #3876 has it).
    let root = temp.path().canonicalize().unwrap();
    let workspace = root.join("workspace");
    let bin = root.join("bin");
    fs::create_dir_all(workspace.join(".devcontainer")).unwrap();
    fs::create_dir_all(&bin).unwrap();
    fs::write(
        workspace.join(".devcontainer").join("devcontainer.json"),
        // `echo init> init-ran.txt` means the same in `sh` and `cmd.exe`.
        r#"{
            "name": "host-attach",
            "image": "mcr.microsoft.com/devcontainers/base:ubuntu",
            "initializeCommand": "echo init> init-ran.txt"
        }"#,
    )
    .unwrap();
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    write_fake_devcontainer(&bin);

    // Declared before the harness so it drops after it: `$PATH` stays
    // pinned for as long as the editor can spawn anything.
    let _path = pin_path_with_dir_first(&bin);

    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new().with_working_dir(workspace.clone()),
    )
    .unwrap();

    bounded_wait(&mut harness, "devcontainer plugin commands", |h| {
        let reg = h.editor().command_registry().read().unwrap();
        reg.get_all().iter().any(|c| c.name == "%cmd.run_lifecycle")
    });
    harness.editor().fire_plugins_loaded_hook();
    bounded_wait(&mut harness, "the Reopen in Container popup", |h| {
        let s = h.screen_to_string();
        s.contains("Dev Container Detected") && s.contains("Reopen in Container")
    });
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // The fake fails `up`, so the attach ends in the failed-attach
    // popup either way. On Windows it used to end there earlier,
    // before the log folder was made and before `up` ran.
    bounded_wait(&mut harness, "the attach-failed popup", |h| {
        h.screen_to_string().contains("Dev Container Attach Failed")
    });

    assert!(
        workspace.join("init-ran.txt").is_file(),
        "the string-form initializeCommand must run in the workspace.\nScreen:\n{}",
        harness.screen_to_string()
    );

    let log_dir = workspace.join(".fresh-cache").join("devcontainer-logs");
    assert!(
        log_dir.is_dir(),
        "the attach must create the build-log folder {log_dir:?} before running \
         `devcontainer up`.\nScreen:\n{}",
        harness.screen_to_string()
    );
    assert_eq!(
        fs::read_to_string(workspace.join(".fresh-cache").join(".gitignore")).ok(),
        Some("*\n".to_string()),
        "the cache folder must ignore itself in git"
    );

    let logs: Vec<String> = fs::read_dir(&log_dir)
        .unwrap()
        .map(|e| fs::read_to_string(e.unwrap().path()).unwrap_or_default())
        .collect();
    assert!(
        logs.iter()
            .any(|l| l.contains("error: fake devcontainer does not build")),
        "the build log must hold the CLI's stderr; logs: {logs:?}"
    );
}
