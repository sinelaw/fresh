//! E2E: the status bar counts a document's words.
//!
//! In the study, a writer who had to stay under 300 words found no count
//! in the status bar, the palette or Help, and ran `wc -w` in a terminal.
#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

fn open(name: &str, text: &str) -> (EditorTestHarness, tempfile::TempDir) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "word_count");
    copy_plugin_lib(&plugins_dir);
    let path = root.join(name);
    std::fs::write(&path, text).unwrap();
    let mut h = EditorTestHarness::create(
        100,
        20,
        HarnessOptions::new()
            .with_working_dir(root)
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    (h, temp_dir)
}

/// The status bar: the row with the cursor's position on it.
fn status_bar(h: &EditorTestHarness) -> String {
    h.screen_to_string()
        .lines()
        .find(|l| l.contains("Ln "))
        .unwrap_or("")
        .to_string()
}

#[test]
fn the_status_bar_counts_the_words_selected_and_typed() {
    // Five words: the heading's `#` and the emphasis are no words.
    let (mut h, _tmp) = open("essay.md", "# Walking Home\n\nThe **streets** were\n");
    h.wait_until(|h| status_bar(h).contains("Words: 5"))
        .unwrap();

    // The body's line selected: three words of the five.
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::End, KeyModifiers::SHIFT).unwrap();
    h.wait_until(|h| status_bar(h).contains("Words: 3 of 5"))
        .unwrap();

    // A word typed in place of them: three in all, nothing selected.
    h.type_text("Empty").unwrap();
    h.wait_until(|h| status_bar(h).contains("Words: 3") && !status_bar(h).contains(" of "))
        .unwrap();
}

#[test]
fn code_has_no_word_count() {
    let (mut h, _tmp) = open("main.rs", "fn main() { println!(\"hello world\"); }\n");
    h.wait_for_screen_contains("main.rs").unwrap();
    // A frame or two for the plugin to have answered, then none shown.
    for _ in 0..10 {
        h.process_async_and_render().unwrap();
    }
    assert!(!status_bar(&h).contains("Words:"), "{}", status_bar(&h));
}
