//! After Save As, the buffer is the new file's: a later save writes the new
//! file and leaves the old one as it was (in local mode on a workspace
//! server too, where the buffer moves to the new file's document).

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

#[test]
fn a_save_after_save_as_writes_the_new_file() {
    let temp = tempfile::tempdir().unwrap();
    let old = temp.path().join("old.txt");
    let new = temp.path().join("new.txt");
    std::fs::write(&old, "base\n").unwrap();

    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )
    .unwrap();
    harness.open_file(&old).unwrap();
    harness.render().unwrap();

    harness.type_text("first ").unwrap();
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Save File As").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_screen_contains("Save as:").unwrap();
    // The prompt holds the current path: replace it.
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text(&new.to_string_lossy()).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|_| std::fs::read_to_string(&new).is_ok_and(|t| t == "first base\n"))
        .unwrap();

    harness.type_text("second ").unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .wait_until(|_| std::fs::read_to_string(&new).is_ok_and(|t| t == "first second base\n"))
        .unwrap();
    assert_eq!(std::fs::read_to_string(&old).unwrap(), "base\n");
}
