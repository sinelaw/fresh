//! Edges of the hanging indent of a soft-wrapped line (Wrap Indent on).
//!
//! 1. A click inside the blank hanging indent of a continuation row put the
//!    cursor at the *end* of that row: the indent maps to no source byte, the
//!    lookup searched only leftwards for one, found none, and fell back to the
//!    row's end. It belongs at the row's first character, just as a click in
//!    the indentation area to the left of the text lands next to it.
//! 2. Leading whitespace too wide to leave a usable continuation row gave a
//!    seemingly random hanging indent: the measurement dropped the indent to
//!    zero once it grew too wide, then kept measuring the rest of the
//!    whitespace from zero. A line whose indent leaves too little room now
//!    gets no hanging indent at all.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config::Config;

fn harness(width: u16, tab_size: usize) -> EditorTestHarness {
    let mut config = Config::default();
    config.editor.tab_size = tab_size;
    config.editor.line_wrap = true;
    config.editor.wrap_indent = true;
    EditorTestHarness::create(width, 24, HarnessOptions::new().with_config(config)).unwrap()
}

/// Numbered words so every wrapped row starts with a token that appears
/// exactly once in the file.
fn words(n: usize) -> String {
    (0..n)
        .map(|i| format!("w{i:02}"))
        .collect::<Vec<_>>()
        .join(" ")
}

#[test]
fn click_in_hanging_indent_lands_at_the_row_start() {
    let mut harness = harness(80, 4);
    let text = format!("{}{}\n", "\t".repeat(8), words(60));
    let _fixture = harness.load_buffer_from_text(&text).unwrap();
    harness.render().unwrap();

    // Eight tabs at tab_size 4: the text starts 32 columns into the line.
    let (w00_x, row) = harness.find_text_on_screen("w00").expect("line visible");
    let x0 = w00_x - 32;
    let row_start = (w00_x, row + 1);
    let token: String = (0..3)
        .map(|i| {
            harness
                .get_cell(row_start.0 + i, row_start.1)
                .unwrap_or_default()
        })
        .collect();
    assert!(
        token.starts_with('w'),
        "the continuation row should open at the hanging indent, got {token:?}\n{}",
        harness.screen_to_string()
    );
    let expected_byte = text.find(&format!(" {token} ")).unwrap() + 1;

    for click_x in [x0, x0 + 5, w00_x - 1] {
        harness.mouse_click(click_x, row + 1).unwrap();
        harness.render().unwrap();
        assert_eq!(
            harness.cursor_position(),
            expected_byte,
            "a click at column {} of the blank indent should land on `{token}`\n{}",
            click_x - x0,
            harness.screen_to_string()
        );
        assert_eq!(harness.screen_cursor_position(), row_start);
    }
}

/// 30 leading spaces in a pane about 32 columns wide: too wide to indent the
/// continuation rows by, so they get no hanging indent. They used to get 7,
/// the whitespace measured after the indent had been dropped.
#[test]
fn overwide_space_indent_gives_no_hanging_indent() {
    let mut harness = harness(40, 4);
    let _fixture = harness
        .load_buffer_from_text(&format!("MARK\n{}{}\n", " ".repeat(30), words(30)))
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();

    // The unindented first line marks the text area's left edge.
    let (x0, mark_row) = harness.find_text_on_screen("MARK").expect("line visible");
    let (w00_x, w00_row) = harness.find_text_on_screen("w00").expect("line visible");
    assert!(
        w00_row > mark_row + 1,
        "the indented line should wrap\n{screen}"
    );
    assert_eq!(w00_x, x0, "no hanging indent before `w00`\n{screen}");
    for r in [w00_row + 1, w00_row + 2] {
        assert_eq!(
            harness.get_cell(x0, r).as_deref(),
            Some("w"),
            "continuation row {r} should start at the text area's left edge\n{screen}"
        );
    }
}

/// 20 leading tabs at tab_size 8 (160 columns) in a pane narrower than that:
/// the whitespace itself wraps, and every continuation row starts at the left
/// edge — no indent made of the tabs counted after the indent was dropped.
#[test]
fn overwide_tab_indent_gives_no_hanging_indent() {
    let mut harness = harness(100, 8);
    let _fixture = harness
        .load_buffer_from_text(&format!("MARK\n{}{}\n", "\t".repeat(20), words(60)))
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();

    let (x0, mark_row) = harness.find_text_on_screen("MARK").expect("line visible");
    let (w00_x, w00_row) = harness.find_text_on_screen("w00").expect("line visible");
    // The leading tabs fill one row (eleven tabs, 88 columns) and the
    // remaining nine (72 columns) open the next with no indent before them,
    // so the text starts on the line's second row, 72 columns in.
    assert_eq!(
        (w00_x - x0, w00_row),
        (72, mark_row + 2),
        "`w00` 72 columns into the line's second row\n{screen}"
    );
    for r in [w00_row + 1, w00_row + 2] {
        assert_eq!(
            harness.get_cell(x0, r).as_deref(),
            Some("w"),
            "continuation row {r} should start at the text area's left edge\n{screen}"
        );
    }
}
