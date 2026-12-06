//! The LSP Rename Symbol prompt stays up when the mouse merely moves (#3916).
//!
//! Terminals that report motion send an event the moment the mouse stirs, so
//! a prompt that closed on any mouse event flashed and vanished when opened
//! from the LSP menu, or when the mouse moved while the new name was typed.
//! Motion, the wheel and a stray release now leave it up, as they leave
//! every other prompt up; a press still dismisses it, as before.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers, MouseButton, MouseEvent, MouseEventKind};

const PROMPT: &str = "Rename to:";

/// A Rust file with the cursor on `value`, and the rename prompt open on it.
/// With no server running, Rename Symbol opens its prompt straight away.
fn rename_prompt_open() -> (EditorTestHarness, tempfile::TempDir) {
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("lib.rs");
    std::fs::write(&file, "fn calc(value: i32) -> i32 {\n    value * 2\n}\n").unwrap();
    let mut h = EditorTestHarness::new(80, 24).unwrap();
    h.open_file(&file).unwrap();
    h.render().unwrap();
    let (col, row) = h
        .find_text_on_screen("value")
        .expect("the file is on screen");
    h.mouse_click(col + 1, row).unwrap();
    h.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains(PROMPT).unwrap();
    (h, dir)
}

fn send(h: &mut EditorTestHarness, kind: MouseEventKind, col: u16, row: u16) {
    h.send_mouse(MouseEvent {
        kind,
        column: col,
        row,
        modifiers: KeyModifiers::NONE,
    })
    .unwrap();
    h.render().unwrap();
}

#[test]
fn mouse_motion_does_not_cancel_the_rename_prompt() {
    let (mut h, _dir) = rename_prompt_open();

    // Bare motion, over the text and elsewhere.
    send(&mut h, MouseEventKind::Moved, 30, 10);
    send(&mut h, MouseEventKind::Moved, 10, 1);
    h.assert_screen_contains(PROMPT);

    // The release of the click that chose Rename Symbol from the menu.
    send(&mut h, MouseEventKind::Up(MouseButton::Left), 10, 1);
    h.assert_screen_contains(PROMPT);

    // The wheel.
    send(&mut h, MouseEventKind::ScrollDown, 10, 1);
    send(&mut h, MouseEventKind::ScrollUp, 10, 1);
    h.assert_screen_contains(PROMPT);

    // Typing the new name still works after all that, and reaches the prompt.
    h.type_text("_x").unwrap();
    h.wait_for_screen_contains("Rename to: value_x").unwrap();
}

#[test]
fn a_click_still_cancels_the_rename_prompt() {
    let (mut h, _dir) = rename_prompt_open();
    let (col, row) = h.find_text_on_screen("* 2").expect("the body is on screen");
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains(PROMPT))
        .unwrap();
}
