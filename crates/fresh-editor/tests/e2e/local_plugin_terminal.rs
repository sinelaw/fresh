//! A plugin's `createTerminal({ local: true })` opens the user's shell on
//! this computer even when the window's terminals run elsewhere (an SSH host,
//! a container). The window here gets a stand-in remote authority whose
//! terminal wrapper announces itself (`IN-REMOTE-42`) before starting a
//! shell, so the screen says which side a terminal opened on. A local one's
//! tab says so too, `(local)`, where the window's terminals run elsewhere.
//!
//! Requires a working PTY (/dev/ptmx); skips when unavailable, like the other
//! terminal e2e tests.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::services::authority::{
    Authority, AuthorityPayload, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
};
use fresh_core::api::PluginCommand;
use portable_pty::{native_pty_system, PtySize};

fn pty_available() -> bool {
    native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

/// A window whose terminals open through a wrapper that prints
/// `IN-REMOTE-42` (computed, so the wrapper's own command line never shows
/// the marker) and then runs a shell: what a container or SSH window's
/// wrapper does, with a marker instead of `docker exec` / `ssh`.
fn harness_with_remote_terminals(dir: &std::path::Path) -> EditorTestHarness {
    let mut config = Config::default();
    config.terminal.jump_to_end_on_output = false;
    let mut harness = EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(dir.to_path_buf())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    let remote = Authority::from_plugin_payload(
        AuthorityPayload {
            filesystem: FilesystemSpec::Local,
            spawner: SpawnerSpec::Local,
            terminal_wrapper: TerminalWrapperSpec::Explicit {
                command: "sh".into(),
                args: vec!["-c".into(), "echo IN-REMOTE-$((40+2)); exec sh".into()],
                manages_cwd: true,
            },
            display_label: "Container:fake".to_string(),
            place_name: None,
            path_translation: None,
        },
        std::sync::Arc::new(fresh::services::workspace_trust::WorkspaceTrust::permissive()),
        std::sync::Arc::new(fresh::services::env_provider::EnvProvider::inactive()),
    )
    .expect("a local-backed payload is valid");
    let window = harness.editor_mut().active_window_id();
    harness.editor_mut().set_session_authority(window, remote);
    harness
}

fn create_terminal(harness: &mut EditorTestHarness, local: bool) {
    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::CreateTerminal {
            cwd: None,
            direction: None,
            ratio: None,
            focus: Some(true),
            persistent: false,
            window_id: None,
            command: None,
            title: None,
            resume: None,
            resume_requires: None,
            relaunch: None,
            env: None,
            allow_script: false,
            local,
            request_id: 0,
        })
        .expect("the terminal should spawn");
}

/// Type `echo <prefix>-$((40+2))` into the focused terminal and wait for the
/// shell to answer `<prefix>-42`: a shell is running there.
fn shell_answers(harness: &mut EditorTestHarness, prefix: &str) {
    harness
        .type_text(&format!("echo {prefix}-$((40+2))"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    let answer = format!("{prefix}-42");
    harness
        .wait_until(|h| h.screen_to_string().contains(&answer))
        .unwrap();
}

/// Without `local`, the window's wrapper starts the terminal: the stand-in
/// is what a remote window's terminals go through.
#[test]
fn a_plugin_terminal_opens_where_the_window_runs() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let dir = tempfile::tempdir().unwrap();
    let mut harness = harness_with_remote_terminals(dir.path());
    create_terminal(&mut harness, false);
    harness
        .wait_until(|h| h.screen_to_string().contains("IN-REMOTE-42"))
        .unwrap();
    assert!(
        !tab_bar(&harness).contains("(local)"),
        "{}",
        tab_bar(&harness)
    );
}

/// With `local`, the user's own shell starts on this computer: the window's
/// wrapper never runs, and the shell answers what is typed into it.
#[test]
fn a_local_plugin_terminal_opens_on_this_computer() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let dir = tempfile::tempdir().unwrap();
    let mut harness = harness_with_remote_terminals(dir.path());
    create_terminal(&mut harness, true);
    shell_answers(&mut harness, "LOCAL");
    assert!(
        !harness.screen_to_string().contains("IN-REMOTE-42"),
        "{}",
        harness.screen_to_string()
    );
    // Its tab says it runs here, whatever auto-naming calls it meanwhile.
    harness
        .wait_until(|h| tab_bar(h).contains("(local)"))
        .unwrap();
}

/// In a window whose terminals run here anyway, `(local)` would say nothing:
/// the tab is named as any other.
#[test]
fn a_local_plugin_terminal_in_a_local_window_is_not_marked() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let dir = tempfile::tempdir().unwrap();
    let mut config = Config::default();
    config.terminal.jump_to_end_on_output = false;
    let mut harness = EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(dir.path().to_path_buf())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    create_terminal(&mut harness, true);
    shell_answers(&mut harness, "HERE");
    assert!(
        !tab_bar(&harness).contains("(local)"),
        "{}",
        tab_bar(&harness)
    );
}

/// The tab bar: row 1 (row 0 is the menu bar).
fn tab_bar(harness: &EditorTestHarness) -> String {
    harness.screen_row_text(1)
}

/// A local terminal whose shell exits is restarted where it ran: on this
/// computer, not through the window's wrapper, and still named `(local)`.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell
fn a_restarted_local_terminal_stays_on_this_computer() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let dir = tempfile::tempdir().unwrap();
    let mut harness = harness_with_remote_terminals(dir.path());
    create_terminal(&mut harness, true);
    shell_answers(&mut harness, "FIRST");
    harness.type_text("exit").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("⟳ Restart"))
        .unwrap();
    let (col, row) = harness.find_text_on_screen("⟳ Restart").unwrap();
    harness.mouse_click(col + 2, row).unwrap();
    harness.render().unwrap();
    shell_answers(&mut harness, "AGAIN");
    assert!(
        !harness.screen_to_string().contains("IN-REMOTE-42"),
        "{}",
        harness.screen_to_string()
    );
    harness
        .wait_until(|h| tab_bar(h).contains("(local)"))
        .unwrap();
}
