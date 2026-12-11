//! `editor.setSplitBuffer(splitId, …)` with a split that no longer exists.
//!
//! A plugin keeps the split ids it was given, and the user can close one of
//! those splits at any time. `SplitManager::set_split_buffer` treats an
//! unknown leaf as unreachable, so a plugin restoring a buffer into a split
//! the user had closed panicked and took the whole editor down (found with
//! the cellular-automaton plugin: animate every split, close one, stop).
//! It must be a no-op instead, like `setSplitRatio` (#2770).

#![cfg(feature = "plugins")]

use crate::common::harness::EditorTestHarness;
use fresh::services::plugins::api::PluginCommand;
use fresh_core::SplitId;
use std::fs;

fn snapshot_active_split(harness: &EditorTestHarness) -> Option<usize> {
    let snapshot_handle = harness.editor().plugin_manager().state_snapshot_handle()?;
    let snapshot = snapshot_handle.read().ok()?;
    Some(snapshot.active_split_id)
}

#[test]
fn set_split_buffer_on_a_closed_split_does_not_panic() {
    let temp = tempfile::tempdir().unwrap();
    let path = temp.path().join("hello.txt");
    fs::write(&path, "hello split\n").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.editor_mut().open_file(&path).unwrap();
    harness.tick_and_render().unwrap();
    let buffer = harness.editor().active_buffer();

    // A second split, whose id a plugin could have kept, then closed.
    harness
        .editor_mut()
        .dispatch_action_for_tests(fresh::input::keybindings::Action::SplitVertical);
    harness.tick_and_render().unwrap();
    let closed = snapshot_active_split(&harness).expect("the new split is active");
    harness
        .editor_mut()
        .dispatch_action_for_tests(fresh::input::keybindings::Action::CloseSplit);
    harness.tick_and_render().unwrap();
    let remaining = snapshot_active_split(&harness).expect("one split is left");
    assert_ne!(remaining, closed, "precondition: the split was closed");

    // Before the fix this aborted the process via `unreachable!`.
    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::SetSplitBuffer {
            split_id: SplitId(closed),
            buffer_id: buffer,
        })
        .expect("setSplitBuffer on a closed split must be a graceful no-op");
    harness.tick_and_render().unwrap();

    // The editor is still running and showing the file in the split that is left.
    assert_eq!(snapshot_active_split(&harness), Some(remaining));
    harness.assert_screen_contains("hello split");
}
