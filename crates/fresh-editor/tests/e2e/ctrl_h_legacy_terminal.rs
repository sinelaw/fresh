//! Ctrl+H from a terminal (the raw byte 0x08) deletes the word before the
//! cursor: it is the byte terminals send for Ctrl+Backspace (and PuTTY's
//! for Backspace), so it can't be Replace, as it is in other editors.
//!
//! In the usability study a writer pressed Ctrl+H for Replace and part of
//! a heading went without a word. The first time Ctrl+H takes text away, a
//! notice says what happened, with Undo and Replace in it; it doesn't take
//! the keyboard, and it doesn't come back.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::session_daemon::input_parser::{Event, InputParser};
use tempfile::TempDir;

/// Feed raw terminal bytes through the parser into the editor, exactly as
/// session mode does on the server side.
fn send_bytes(harness: &mut EditorTestHarness, bytes: &[u8]) {
    for event in InputParser::new().parse(bytes) {
        if let Event::Key(press) = event {
            harness.send_key_press(press).unwrap();
        }
    }
}

#[test]
fn ctrl_h_says_what_it_deleted_the_first_time() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("plan.md");
    std::fs::write(&file_path, "We meet on Monday.\n").unwrap();
    let mut config = Config::default();
    // Pin the "default" keymap; `Config::default()` picks `macos` on macOS.
    config.active_keybinding_map = fresh::config::KeybindingMapName("default".to_string());
    let mut h =
        EditorTestHarness::create(100, 24, HarnessOptions::new().with_config(config)).unwrap();
    h.open_file(&file_path).unwrap();
    h.render().unwrap();

    // At the start of the file it deletes nothing, and says nothing.
    send_bytes(&mut h, b"\x08");
    h.render().unwrap();
    assert!(!h.screen_to_string().contains("Ctrl+H deleted a word"));

    // At the end of the line: the word goes, and the notice says so.
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    send_bytes(&mut h, b"\x08");
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert!(
        !screen.contains("Monday."),
        "the word before the cursor went:\n{screen}"
    );
    assert!(
        screen.contains("Ctrl+H deleted a word"),
        "the notice says so:\n{screen}"
    );
    assert!(
        screen.contains("Undo (Ctrl+Z)") && screen.contains("Replace... (Ctrl+R)"),
        "{screen}"
    );

    // The keyboard stayed in the document; Undo from the notice puts the
    // word back.
    h.send_key(KeyCode::Char('t'), KeyModifiers::ALT).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("We meet on Monday."),
        "Undo put it back:\n{screen}"
    );
    assert!(!screen.contains("Ctrl+H deleted a word"), "{screen}");

    // Once is enough: the next Ctrl+H deletes without the notice.
    send_bytes(&mut h, b"\x08");
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert!(!screen.contains("Monday."), "{screen}");
    assert!(!screen.contains("Ctrl+H deleted a word"), "{screen}");
}
