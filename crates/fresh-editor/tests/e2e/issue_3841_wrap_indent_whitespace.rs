//! Issue #3841 — the hanging indent of a soft-wrapped line.
//!
//! Two defects, both on the continuation rows of a tab-indented line with
//! Wrap Indent on:
//!
//! 1. The hanging indent is padding the wrap injects, not characters in the
//!    file, yet with space indicators on it drew a `·` per column.
//! 2. Its width was measured with a fixed 8-column tab stop while the line
//!    itself is drawn with the buffer's `tab_size`, so at `tab_size` 4 two
//!    leading tabs (8 columns on screen) produced a 16-column hanging indent,
//!    and eight tabs a 64-column one.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config::Config;
use tempfile::TempDir;

/// Two leading tabs, then numbered words so every wrapped row starts with a
/// token that appears exactly once in the file.
fn content() -> String {
    let words: Vec<String> = (0..60).map(|i| format!("w{i:02}")).collect();
    format!("def f():\n\tif True:\n\t\treturn {}\n", words.join(" "))
}

fn harness(file: &std::path::Path, show_spaces: bool) -> EditorTestHarness {
    let mut config = Config::default();
    config.editor.tab_size = 4;
    config.editor.line_wrap = true;
    config.editor.wrap_indent = true;
    config.editor.whitespace_show = true;
    config.editor.whitespace_tabs_leading = true;
    config.editor.whitespace_spaces_leading = show_spaces;
    let mut harness =
        EditorTestHarness::create(80, 24, HarnessOptions::new().with_config(config)).unwrap();
    harness.open_file(file).unwrap();
    harness.render().unwrap();
    harness
}

/// `(text_area_x, first_row)`: the column the wrapped line's text starts at
/// (column 0 of the line, before the tabs) and the screen row of its first
/// visual row.
fn wrapped_line_origin(harness: &EditorTestHarness) -> (u16, u16) {
    let (col, row) = harness.find_text_on_screen("return").unwrap_or_else(|| {
        panic!(
            "expected `return` on screen\n{}",
            harness.screen_to_string()
        )
    });
    // Two tabs at tab_size 4 put `return` 8 columns into the line.
    (col - 8, row)
}

fn cells(harness: &EditorTestHarness, row: u16, from: u16, len: u16) -> Vec<String> {
    (from..from + len)
        .map(|x| harness.get_cell(x, row).unwrap_or_default())
        .collect()
}

#[test]
fn hanging_indent_draws_no_space_markers() {
    let temp_dir = TempDir::new().unwrap();
    let file = temp_dir.path().join("wrap.py");
    std::fs::write(&file, content()).unwrap();
    let harness = harness(&file, true);
    let screen = harness.screen_to_string();

    let (x0, row) = wrapped_line_origin(&harness);
    assert_eq!(
        cells(&harness, row, x0, 8),
        vec!["→", " ", " ", " ", "→", " ", " ", " "],
        "the real tabs keep their arrows\n{screen}"
    );
    let continuation = cells(&harness, row + 1, x0, 8);
    assert!(
        continuation.iter().all(|c| c == " "),
        "the hanging indent holds no spaces from the file, so it carries no \
         `·` markers; got {continuation:?}\n{screen}"
    );
}

#[test]
fn hanging_indent_uses_the_buffer_tab_size() {
    let temp_dir = TempDir::new().unwrap();
    let file = temp_dir.path().join("wrap.py");
    std::fs::write(&file, content()).unwrap();
    let harness = harness(&file, false);
    let screen = harness.screen_to_string();

    let (x0, row) = wrapped_line_origin(&harness);
    for r in [row + 1, row + 2] {
        let text = harness.screen_row_text(r);
        let indent_end = x0 + 8;
        assert!(
            cells(&harness, r, x0, 8).iter().all(|c| c == " "),
            "continuation row {r} should be blank across the 8-column indent\n{screen}"
        );
        assert_eq!(
            harness.get_cell(indent_end, r).as_deref(),
            Some("w"),
            "continuation row {r} should start its text where the first row's \
             text starts (8 columns: two tabs at tab_size 4), row was {text:?}\n{screen}"
        );
    }
}

/// Layout and input agree on the corrected indent: clicking the first
/// character of a continuation row puts the cursor on that character, and
/// the cursor is drawn where the click landed.
#[test]
fn click_on_continuation_row_lands_on_the_clicked_character() {
    let temp_dir = TempDir::new().unwrap();
    let file = temp_dir.path().join("wrap.py");
    let text = content();
    std::fs::write(&file, &text).unwrap();
    let mut harness = harness(&file, false);

    let (x0, row) = wrapped_line_origin(&harness);
    let (click_x, click_y) = (x0 + 8, row + 1);
    // The token the continuation row opens with, e.g. `w15`.
    let token: String = cells(&harness, click_y, click_x, 3).concat();
    assert!(token.starts_with('w'), "unexpected row start {token:?}");
    let expected_byte = text
        .find(&format!(" {token} "))
        .map(|i| i + 1)
        .unwrap_or_else(|| panic!("{token:?} not found in the file"));

    harness.mouse_click(click_x, click_y).unwrap();
    harness.render().unwrap();

    assert_eq!(
        harness.cursor_position(),
        expected_byte,
        "the click should land on `{token}`\n{}",
        harness.screen_to_string()
    );
    assert_eq!(
        harness.screen_cursor_position(),
        (click_x, click_y),
        "the cursor should be drawn where the click landed"
    );
}
