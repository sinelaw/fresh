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

/// **What the popup says about the cell, on screen.**
///
/// `theme_info_description` builds the `Region:` line, the key names, the
/// colour swatches, and chooses between the "Open in Theme Editor" row and
/// the no-key fallback. Asserting only that the frame says "Theme Info"
/// leaves all of that free to regress — a builder that always took the
/// fallback, or named the wrong key, would ship green. These were asserted
/// over a *toolbar* cell before (#2362); the caret can only be in a buffer,
/// so they are asserted over a buffer cell now.
#[test]
fn the_inspector_names_the_keys_of_the_cell_the_caret_is_on() {
    let mut harness = with_a_file();
    open_inspector(&mut harness);

    harness.assert_screen_contains("Theme Info");
    // The caret starts on the first cell of the text, which the editor paints
    // from its own pair — so the popup names that pair, and names it as the
    // caret's region rather than falling back.
    harness.assert_screen_contains("Region: Cursor");
    harness.assert_screen_contains("editor.fg");
    harness.assert_screen_contains("editor.bg");
    harness.assert_screen_not_contains("No theme key recorded here.");
    // With a key to open, the action row is offered.
    harness.assert_screen_contains("Open in Theme Editor");
}

/// And it names *the caret's own cell*, by that cell's keys.
///
/// **This is what pins the column.** Comparing whole screens does not: the
/// popup is anchored one cell down-right of the caret, so moving the caret
/// moves the box and the screens differ whatever the box says. An off-by-
/// gutter-width column would report the line-number gutter's keys and still
/// look like it worked. So the keys are the assertion, and the cell is made
/// to change its keys underneath a caret that stays put — selecting it swaps
/// the background key, which needs no async highlighter to land.
#[test]
fn the_inspector_names_the_keys_of_the_caret_cell_as_they_change() {
    let mut harness = with_a_file();

    // Caret on the `h` of `hello world`: the editor's own pair, and in
    // particular *not* the gutter's, which is the cell one column left.
    open_inspector(&mut harness);
    harness.assert_screen_contains("Background: editor.bg");
    harness.assert_screen_not_contains("editor.selection_bg");
    harness.assert_screen_not_contains("ui.line_number");

    // Dismiss, then select that same cell: Right then Shift+Left leaves the
    // caret on it with the selection covering it.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Left, KeyModifiers::SHIFT)
        .unwrap();
    harness.render().unwrap();

    // Same caret, same column — a different background key, because the cell
    // under it is painted differently now.
    open_inspector(&mut harness);
    harness.assert_screen_contains("editor.selection_bg");
    harness.assert_screen_not_contains("ui.line_number");
}

/// **The caret has to be on screen for the popup to mean anything.**
///
/// `cursor_screen_position` counts rows from the viewport's top byte without
/// clamping, so with the caret scrolled above the viewport it reports row 0 —
/// the pane's first visible row, which is another line's cell entirely. The
/// popup would then name keys the user reads as the caret's. Wheel-scrolling
/// leaves the caret behind exactly this way, so the command says why instead.
///
/// Dispatching the key also scrolls the caret back into view, so the refusal
/// is recoverable by pressing again — which is what the message says, and
/// what the second half of this test pins.
#[test]
fn the_inspector_declines_when_the_caret_is_scrolled_out_of_view() {
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 12, Default::default()).unwrap();
    let file = harness.project_dir().unwrap().join("long.txt");
    let text: String = (0..200)
        .map(|i| {
            format!(
                "line {i}
"
            )
        })
        .collect();
    fs::write(&file, &text).unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    // The caret is on line 0. Wheel the viewport well past it without moving
    // it, which is what `skip_ensure_visible` exists to allow.
    for _ in 0..30 {
        harness
            .send_mouse(MouseEvent {
                kind: MouseEventKind::ScrollDown,
                column: 10,
                row: 4,
                modifiers: KeyModifiers::NONE,
            })
            .unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_not_contains("line 0 ");

    open_inspector(&mut harness);
    harness.assert_screen_not_contains("Theme Info");
    harness.assert_screen_contains("Cursor was off screen");

    // That keystroke brought the caret back, so the next one answers.
    harness.assert_screen_contains("line 0 ");
    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");
    harness.assert_screen_contains("Region: Cursor");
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

/// **Ctrl+Right-Click opens it, on the cell under the pointer.**
///
/// The gesture is a keymap entry now (`"key": "RightClick"`,
/// `"modifiers": ["ctrl"]`, bound to `show_theme_info_at_pointer`) rather
/// than a listener hardcoded in the view, which is what #3932 asked for. It
/// reads the *pointer's* cell, not the caret's, so unlike the keyboard route
/// it can report a cell the caret can never reach.
#[test]
fn ctrl_right_click_opens_the_inspector_on_the_pointer_cell() {
    let mut harness = with_a_file();
    harness.assert_screen_not_contains("Theme Info");

    // The caret is on line 1; press on line 2, in the gutter, which is a
    // cell the caret cannot occupy and is filed under its own keys.
    let gutter_col = 1;
    for kind in [
        MouseEventKind::Down(MouseButton::Right),
        MouseEventKind::Up(MouseButton::Right),
    ] {
        harness
            .send_mouse(MouseEvent {
                kind,
                column: gutter_col,
                row: 2,
                modifiers: KeyModifiers::CONTROL,
            })
            .unwrap();
    }
    harness.render().unwrap();

    harness.assert_screen_contains("Theme Info");
    harness.assert_screen_contains("Region: Line Numbers");
    harness.assert_screen_contains("editor.line_number_fg");
    // Not the caret's cell, which the keyboard route would have reported.
    harness.assert_screen_not_contains("Region: Cursor");
}

/// A right-click with no modifier is bound to nothing, so it opens nothing.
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

/// **Pressing the binding twice.** The first thing a user does, and nothing
/// pinned it: the layer declares `Dismiss { any_key }.passing_through()`, so
/// the second press produces both a dismissal and the action out of one
/// keystroke, and which of the two lands last is a matter of dispatch order.
/// Whatever that order is, it must not leave the popup flickering or stuck —
/// this records what it actually does so a change to the order is visible.
#[test]
fn pressing_the_binding_twice_leaves_the_inspector_in_a_defined_state() {
    let mut harness = with_a_file();

    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");

    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");

    // And a third press is the same: it is idempotent, not a toggle that
    // happens to land on "open" every other time.
    open_inspector(&mut harness);
    harness.assert_screen_contains("Theme Info");

    // An ordinary key still closes it.
    harness
        .send_key(KeyCode::Char('j'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Theme Info");
}
