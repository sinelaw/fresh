//! The theme inspector: how it opens, what it reports, and how it goes away.
//!
//! **Ctrl+Right-Click is an ordinary keybinding** (#3932). It used to be a
//! capture-phase listener on the whole frame that matched the chord itself
//! and stopped the press, so that one gesture could never reach the
//! `mouse_click` plugin hook however the user configured things. The chord
//! lives in `default.json` now — `"key": "RightClick"`, `"modifiers":
//! ["ctrl"]`, bound to `show_theme_info_at_pointer` — and resolves through
//! the same tables as any key, so rebinding or freeing it is a config edit.
//!
//! The popup's layer declares `Dismiss { any_key }.passing_through()`: any
//! key closes it, and the key still goes where it was aimed — the same
//! "dismiss and go on" an unfocused hover tooltip gets. With the cursor in a
//! buffer, the buffer answers every key, and the dismissal was only asked
//! once the focus chain had declined the key, so the inspector stayed up for
//! good while the keys went on to the buffer.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
use std::fs;

/// Ctrl+Right-Click at a screen cell — the default keymap's binding.
fn inspect_at(harness: &mut EditorTestHarness, column: u16, row: u16) {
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
fn ctrl_right_click_opens_the_theme_inspector() {
    let mut harness = with_a_file();
    harness.assert_screen_not_contains("Theme Info");

    inspect_at(&mut harness, 12, 2);
    harness.assert_screen_contains("Theme Info");
}

/// **It reports the cell the press landed on**, which is what makes it an
/// inspector rather than a popup: the keys named are the ones that painted
/// *that* cell.
///
/// The gutter is the sharpest case available in a bare buffer — it is a cell
/// the caret can never occupy, and it is filed under its own pair, so a
/// column that drifted by the gutter's width would name the text's keys
/// instead and this would fail.
#[test]
fn the_inspector_names_the_keys_of_the_cell_pressed() {
    let mut harness = with_a_file();

    inspect_at(&mut harness, 1, 2);
    harness.assert_screen_contains("Region: Line Numbers");
    harness.assert_screen_contains("editor.line_number_fg");
    harness.assert_screen_not_contains("No theme key recorded here.");
    // With a key to open, the action row is offered.
    harness.assert_screen_contains("Open in Theme Editor");

    // A press in the text names the editor's own pair instead.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    inspect_at(&mut harness, 12, 2);
    harness.assert_screen_contains("Region: Editor Content");
    harness.assert_screen_not_contains("Region: Line Numbers");
}

/// A right-click with no modifier is bound to nothing, so it opens nothing —
/// and so still reaches whatever else reads a right-click.
#[test]
fn a_plain_right_click_does_not_open_the_inspector() {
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
                modifiers: KeyModifiers::NONE,
            })
            .unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
}

#[test]
fn any_key_closes_the_theme_inspector_over_a_buffer() {
    let mut harness = with_a_file();

    inspect_at(&mut harness, 12, 2);
    harness.assert_screen_contains("Theme Info");

    harness
        .send_key(KeyCode::Char('j'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
    // The key that closed it was not spent on it: it reached the buffer.
    harness.assert_screen_contains("jhello world");
}

/// Pressing the chord again refreshes rather than toggling — the first thing
/// a user does, and nothing pinned it before.
#[test]
fn pressing_the_chord_again_leaves_the_inspector_open() {
    let mut harness = with_a_file();

    for _ in 0..3 {
        inspect_at(&mut harness, 12, 2);
        harness.assert_screen_contains("Theme Info");
    }

    harness
        .send_key(KeyCode::Char('j'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
}
