//! End-to-end tests for the diff_nav plugin, a built-in plugin written in
//! annotated JavaScript (`plugins/diff_nav.js`, checked by inty; see
//! docs/internal/shared-plugin-code-design.md): it loads and runs in the
//! terminal editor as the TypeScript plugins do.

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use tempfile::TempDir;

/// Run a command by its palette name.
fn run_command(harness: &mut EditorTestHarness, name: &str) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text(name).unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
}

/// Unsaved edits on two lines (the saved-diff source; no git here): Next
/// Change visits them in order, then wraps, and Previous Change goes back.
#[test]
fn diff_nav_js_steps_through_unsaved_changes() {
    let temp_dir = TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project");
    let plugins_dir = project_root.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "diff_nav");
    assert!(plugins_dir.join("diff_nav.js").is_file());

    let file = project_root.join("notes.txt");
    fs::write(&file, "one\ntwo\nthree\nfour\nfive\nsix\n").unwrap();
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        24,
        fresh::config::Config::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    // Edit line 2 and line 5, then go back to the top.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.type_text("X").unwrap();
    for _ in 0..3 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.type_text("Y").unwrap();
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(harness.cursor_position(), 0);

    run_command(&mut harness, "Next Change");
    harness.wait_for_screen_contains("Change 1/2").unwrap();
    // "one\n" is 4 bytes: the change starts on line 2.
    assert_eq!(harness.cursor_position(), 4);

    run_command(&mut harness, "Next Change");
    harness.wait_for_screen_contains("Change 2/2").unwrap();

    run_command(&mut harness, "Next Change");
    harness
        .wait_for_screen_contains("Change 1/2 [wrapped]")
        .unwrap();
    assert_eq!(harness.cursor_position(), 4);

    run_command(&mut harness, "Previous Change");
    harness
        .wait_for_screen_contains("Change 2/2 [wrapped]")
        .unwrap();
}
