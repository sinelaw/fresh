//! E2E coverage for `Dev Container: Run Lifecycle Command`, on every OS.
//!
//! One run of `initializeCommand` from the palette, with no container,
//! guards three things:
//!
//! - The `prompt_confirmed` handler reaches the spawn. It used to read
//!   `data.value` while the runtime delivers `{ prompt_type, input,
//!   selected_index }`, and its early return on a missing name swallowed
//!   the request, so the command never ran.
//! - A string command runs through the host's shell (#3876): `cmd.exe` on
//!   Windows, which has no `sh`, and `sh` elsewhere.
//! - It runs in the workspace. Without a working directory it ran wherever
//!   the editor process was, and on Windows `cmd.exe` cannot use the
//!   verbatim `\\?\` workspace path, so it fell back to `C:\Windows`.
//!
//! Why `initializeCommand`: per the dev-container spec it is the host-side
//! prologue, the one hook that runs with no container, so it is the one
//! the palette can run here. The container hooks are covered with the fake
//! CLI in `devcontainer_spec_conformance`.
//!
//! The command, `echo "ran ok"> lifecycle-ran.txt`, works in `sh` and
//! `cmd.exe` alike, and its relative path is what checks the directory.
//! Its quotes check that the command reaches `cmd.exe` as written: passed
//! as an ordinary argument, `"` arrived as `\"` (cmd writes the quotes
//! into the file, `sh` drops them; neither writes a backslash).
//!
//! Without a fix the marker never appears and `wait_until` hangs until
//! nextest's external timeout fires (intentional — CONTRIBUTING forbids
//! in-test timeouts).

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::model::filesystem::Canonical;
use std::fs;

#[test]
fn run_lifecycle_runs_initialize_command_in_the_workspace() {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    // Canonicalized: on Windows this is the verbatim `\\?\C:\...` form a
    // real session's folder has; on macOS it resolves `/var` →
    // `/private/var`.
    let workspace = temp.path().canonical().unwrap();
    let dc = workspace.join(".devcontainer");
    fs::create_dir_all(&dc).unwrap();
    let dc_json = serde_json::json!({
        "name": "fake",
        "image": "ubuntu:22.04",
        "initializeCommand": "echo \"ran ok\"> lifecycle-ran.txt",
    });
    fs::write(dc.join("devcontainer.json"), dc_json.to_string()).unwrap();
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    let marker = workspace.join("lifecycle-ran.txt");

    let mut harness = EditorTestHarness::with_working_dir(160, 40, workspace).unwrap();
    harness.tick_and_render().unwrap();

    let plugin_names: Vec<_> = harness
        .editor()
        .plugin_manager()
        .list_plugins()
        .into_iter()
        .map(|p| p.name)
        .collect();
    assert!(
        plugin_names.iter().any(|n| n == "devcontainer"),
        "`devcontainer` plugin must be loaded. Loaded: {:?}",
        plugin_names
    );

    // Wait for the palette entry with its localized name, so a pending
    // plugin load shows up as this wait rather than a silent hang later.
    harness
        .wait_until(|h| {
            let reg = h.editor().command_registry().read().unwrap();
            reg.get_all().iter().any(|c| {
                c.name == "%cmd.run_lifecycle"
                    && c.get_localized_name() == "Dev Container: Run Lifecycle Command"
            })
        })
        .unwrap();

    // First palette: pick `Dev Container: Run Lifecycle Command`.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Dev Container: Run Lifecycle").unwrap();
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("Dev Container: Run Lifecycle Command")
        })
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Second prompt: the lifecycle picker. `initializeCommand` is the
    // only defined hook, so it is the default selection.
    harness
        .wait_until(|h| h.screen_to_string().contains("initializeCommand"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness.wait_until(|_| marker.is_file()).unwrap();
    // The file can exist before the shell has written it.
    harness
        .wait_until(|_| fs::read_to_string(&marker).is_ok_and(|text| text.contains("ran ok")))
        .unwrap();
    let written = fs::read_to_string(&marker).unwrap();
    assert!(
        !written.contains('\\'),
        "the command must reach the shell as written; it wrote {written:?}"
    );
}
