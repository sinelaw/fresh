//! The theme inspector (Ctrl+Right-Click) goes away on the next key.
//!
//! Its layer declares `Dismiss { any_key }.passing_through()`: any key closes
//! it, and the key still goes where it was aimed — the same "dismiss and go
//! on" an unfocused hover tooltip gets. With the cursor in a buffer, the
//! buffer answers every key, and the dismissal was only asked once the focus
//! chain had declined the key, so the inspector stayed up for good while the
//! keys went on to the buffer.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
use std::fs;

fn ctrl_right_click(harness: &mut EditorTestHarness, column: u16, row: u16) {
    for kind in [
        MouseEventKind::Down(MouseButton::Right),
        MouseEventKind::Up(MouseButton::Right),
    ] {
        harness
            .send_mouse(MouseEvent {
                kind,
                column,
                row,
                modifiers: KeyModifiers::CONTROL,
            })
            .unwrap();
    }
    harness.render().unwrap();
}

#[test]
fn any_key_closes_the_theme_inspector_over_a_buffer() {
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let file = harness.project_dir().unwrap().join("inspect.txt");
    fs::write(&file, "hello world\nsecond line\n").unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    ctrl_right_click(&mut harness, 12, 2);
    harness.assert_screen_contains("Theme Info");

    harness
        .send_key(KeyCode::Char('j'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
    // The key that closed it was not spent on it: it reached the buffer.
    harness.assert_screen_contains("jhello world");
}
