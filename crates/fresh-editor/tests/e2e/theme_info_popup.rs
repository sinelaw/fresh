//! The theme inspector: how it opens, and that it goes away on the next key.
//!
//! **It opens from a keybinding, not from a click (#3932).** It used to be
//! Ctrl+Right-Click, answered by a capture-phase listener on the whole frame
//! that stopped the press — so that one gesture never reached the
//! `mouse_click` plugin hook, although the hook's payload documents every
//! button and modifier. It is the `show_theme_info_at_cursor` action now,
//! Ctrl+Alt+C in the default keymap and in the command palette, and it reads
//! the cell the caret sits on.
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

/// Ctrl+Alt+C — the default keymap's binding for `show_theme_info_at_cursor`.
///
/// Not Ctrl+Alt+I: `Ctrl+I` is 0x09, so a legacy terminal sends that chord
/// as Alt+Tab and the binding would never fire outside the kitty protocol.
fn open_inspector(harness: &mut EditorTestHarness) {
    harness
        .send_key(
            KeyCode::Char('c'),
            KeyModifiers::CONTROL | KeyModifiers::ALT,
        )
        .unwrap();
    harness.render().unwrap();
}

fn with_a_file() -> EditorTestHarness {
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let file = harness.project_dir().unwrap().join("inspect.txt");
    fs::write(&file, "hello world\nsecond line\n").unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    harness
}

#[test]
fn the_keybinding_opens_the_theme_inspector_over_a_buffer() {
    let mut harness = with_a_file();
    harness.assert_screen_not_contains("Theme Info");

    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");
}

#[test]
fn any_key_closes_the_theme_inspector_over_a_buffer() {
    let mut harness = with_a_file();

    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");

    harness
        .send_key(KeyCode::Char('j'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
    // The key that closed it was not spent on it: it reached the buffer.
    harness.assert_screen_contains("jhello world");
}

/// **Ctrl+Right-Click is no longer the inspector's gesture (#3932).**
///
/// The popup must not appear for it, or the capture handler is still there
/// under another name and the `mouse_click` hook still cannot see the click.
#[test]
fn ctrl_right_click_no_longer_opens_the_theme_inspector() {
    let mut harness = with_a_file();

    for kind in [
        MouseEventKind::Down(MouseButton::Right),
        MouseEventKind::Up(MouseButton::Right),
    ] {
        harness
            .send_mouse(MouseEvent {
                kind,
                column: 12,
                row: 2,
                modifiers: KeyModifiers::CONTROL,
            })
            .unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
}
