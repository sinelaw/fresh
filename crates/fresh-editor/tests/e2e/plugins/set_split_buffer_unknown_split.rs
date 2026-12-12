//! `editor.setSplitBuffer(splitId, …)` with a split that no longer exists.
//!
//! A plugin keeps the split ids it was given, and the user can close one of
//! those splits at any time. `SplitManager::set_split_buffer` treats an
//! unknown leaf as unreachable, so a plugin restoring a buffer into a split
//! the user had closed panicked and took the whole editor down (found with
//! the cellular-automaton plugin: animate every split, close one, stop).
//! It must be a no-op instead, like `setSplitRatio` (#2770).

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;

const PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

let remembered: { split: number; buffer: number } | null = null;

globalThis.remember_split = function(): void {
    remembered = { split: editor.getActiveSplitId(), buffer: editor.getActiveBufferId() };
    editor.setStatus("REMEMBERED");
};

globalThis.restore_split = function(): void {
    if (remembered) editor.setSplitBuffer(remembered.split, remembered.buffer);
    editor.setStatus("RESTORE SENT");
};

editor.registerCommand("Test: Remember Split", "Remember the active split", "remember_split", null);
editor.registerCommand("Test: Restore Split", "Restore the remembered split", "restore_split", null);
editor.setStatus("Split plugin loaded");
"#;

/// Run a palette command by its name and wait until the screen shows `done`.
fn run(harness: &mut EditorTestHarness, query: &str, done: &str) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text(query).unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(done))
        .unwrap();
}

#[test]
fn set_split_buffer_on_a_closed_split_does_not_crash() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    fs::write(plugins_dir.join("split_probe.ts"), PLUGIN).unwrap();
    let file = project_root.join("hello.txt");
    fs::write(&file, "hello split\n").unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(160, 24, Default::default(), project_root)
            .unwrap();
    harness.open_file(&file).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Split plugin loaded"))
        .unwrap();

    // A second split, whose id the plugin keeps, then closed by the user.
    run(&mut harness, "split vert", "Split pane vertically");
    run(&mut harness, "Test: Remember Split", "REMEMBERED");
    run(&mut harness, "close split", "Closed split");

    // Before the fix this aborted the editor ("not found in split tree").
    run(&mut harness, "Test: Restore Split", "RESTORE SENT");
    harness.render().unwrap();
    harness.assert_screen_contains("hello split");
}
