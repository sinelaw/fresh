//! Where nothing draws a hardware cursor (the GUI: `ratatui-wgpu` has none),
//! the editor paints every caret itself. A buffer always did; the caret of a
//! prompt or a dialog's field — the command palette, Go to Line, a plugin's
//! prompt — is placed for the terminal to draw, and so was invisible there.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use ratatui::style::Modifier;

fn reversed(h: &EditorTestHarness, (x, y): (u16, u16)) -> bool {
    h.get_cell_style(x, y)
        .is_some_and(|s| s.add_modifier.contains(Modifier::REVERSED))
}

#[test]
fn the_command_palettes_caret_is_painted_without_a_hardware_cursor() {
    let mut h = EditorTestHarness::new(100, 30).unwrap();
    h.set_software_cursor_only(true);
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.type_text("sav").unwrap();
    let caret = h
        .render_observing_cursor()
        .unwrap()
        .expect("the palette places its caret");
    assert!(
        reversed(&h, caret),
        "caret at {caret:?} not painted:\n{}",
        h.screen_to_string()
    );
    // Only the caret's cell: the text typed before it is drawn as text.
    assert!(!reversed(&h, (caret.0 - 1, caret.1)));
}

#[test]
fn a_prompts_caret_follows_the_text_it_is_in() {
    let mut h = EditorTestHarness::new(100, 30).unwrap();
    h.set_software_cursor_only(true);
    h.send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    let start = h.render_observing_cursor().unwrap().expect("a caret");
    assert!(reversed(&h, start));
    h.type_text("12").unwrap();
    let after = h.render_observing_cursor().unwrap().expect("a caret");
    assert_eq!(after, (start.0 + 2, start.1));
    assert!(reversed(&h, after));
    assert!(!reversed(&h, start), "the old cell is text again");
}

/// With a terminal to draw the caret, the editor leaves the cell alone: a
/// terminal's block cursor inverts it, and inverting it as well would cancel
/// that out.
#[test]
fn with_a_hardware_cursor_the_prompts_cell_is_left_to_the_terminal() {
    let mut h = EditorTestHarness::new(100, 30).unwrap();
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    let caret = h.render_observing_cursor().unwrap().expect("a caret");
    assert!(!reversed(&h, caret));
}
