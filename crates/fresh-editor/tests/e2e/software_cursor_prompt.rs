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

/// The explorer draws its caret itself, a `▌` in the caret's colour, and
/// places the cursor on it for a terminal. Painting that cell as well turned
/// the bar into its inverse, a half block on the wrong side.
#[test]
fn the_explorers_own_caret_is_not_painted_over() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = fresh::model::filesystem::canonical_path(temp.path()).unwrap();
    std::fs::write(root.join("alpha.txt"), "alpha\n").unwrap();
    let mut h = EditorTestHarness::with_working_dir(100, 30, root).unwrap();
    h.set_software_cursor_only(true);
    h.send_key(KeyCode::Char('b'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_file_explorer_item("alpha.txt").unwrap();
    h.render().unwrap();
    let (x, y) = h
        .screen_to_string()
        .lines()
        .enumerate()
        .find_map(|(y, line)| {
            let x = line.chars().position(|c| c == '▌')?;
            Some((x as u16, y as u16))
        })
        .unwrap_or_else(|| panic!("no explorer caret:\n{}", h.screen_to_string()));
    assert!(
        !reversed(&h, (x, y)),
        "the explorer's caret at {:?} was inverted:\n{}",
        (x, y),
        h.screen_to_string()
    );
}
