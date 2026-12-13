//! #3956: a base character followed by `U+FE0F` (VARIATION SELECTOR-16).
//!
//! `U+FE0F` asks for emoji presentation, so `⚠️` (`U+26A0 U+FE0F`) is drawn in
//! two cells — `unicode-width` measures the *cluster* at 2 — while summing
//! per-codepoint widths over the same text gives 1 (`U+26A0` is 1, the
//! selector 0). The renderer measures clusters; every walk that summed
//! codepoints disagreed with it about where each cell after such a sequence
//! is, and a column ruler marked the wrong character on that row — which is
//! what `a_ruler_marks_the_same_content_column_on_an_emoji_presentation_row`
//! reproduces. The caret is read off the renderer's own per-column map and
//! was already right; the test for it is a guard on that agreement, not a
//! reproducer.
//!
//! Each test runs the natively-wide `U+1F600` (GRINNING FACE, 2 cells with no
//! selector) as its control: it has always been right, and must stay right.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use ratatui::style::Color;

/// The screen cell the caret sits on after `rights` presses of `Right` from
/// the start of the row the caret is already on — what the user sees under
/// the caret.
fn cell_under_caret_after(harness: &mut EditorTestHarness, rights: usize) -> String {
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    for _ in 0..rights {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();
    let (x, y) = harness.screen_cursor_position();
    harness.get_cell(x, y).unwrap_or_default()
}

/// Stepping right over a base + `U+FE0F` pair must leave the caret on the
/// character drawn after it, not inside the glyph's second cell.
///
/// A guard rather than a reproducer: the caret comes from the renderer's own
/// per-visual-column map, so it already agreed with the glyph — and has to go
/// on agreeing now that the column model is measured the same way.
#[test]
fn caret_clears_an_emoji_presentation_sequence_in_one_step() {
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();
    let _fixture = harness
        .load_buffer_from_text("z\u{1F600}abcd\nz\u{26A0}\u{FE0F}abcd\n")
        .unwrap();
    harness.render().unwrap();

    // Control: `z`, then the natively-wide emoji, then `a`.
    assert_eq!(
        cell_under_caret_after(&mut harness, 2),
        "a",
        "control row: two Rights past `z` and `U+1F600` must land on `a`"
    );

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    assert_eq!(
        cell_under_caret_after(&mut harness, 2),
        "a",
        "two Rights past `z` and `U+26A0 U+FE0F` must land on the `a` that is \
         drawn after the glyph, not in the glyph's second cell"
    );
}

/// The default ruler background: `editor.ruler_bg`.
const RULER_BG: Color = Color::Rgb(50, 50, 50);

/// The 1-based content column a ruler is configured for, as a screen x: the
/// gutter (read off the caret at `Home`) plus `column - 1`.
fn ruler_x(harness: &mut EditorTestHarness, column: u16) -> u16 {
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    let (gutter, _) = harness.screen_cursor_position();
    gutter + column - 1
}

/// A ruler marks the cell holding its content column on *every* row, whatever
/// each row's glyphs are.
#[test]
fn a_ruler_marks_the_same_content_column_on_an_emoji_presentation_row() {
    let mut config = Config::default();
    // Content column 7 (1-based) is the `e` of every row below.
    config.editor.rulers = vec![7];

    let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();
    let _fixture = harness
        .load_buffer_from_text(concat!(
            "abXYcdefgh\n",
            "ab\u{1F600}cdefgh\n",
            "ab\u{26A0}\u{FE0F}cdefgh\n",
        ))
        .unwrap();
    harness.render().unwrap();

    let x = ruler_x(&mut harness, 7);
    let (content_first_row, _) = harness.content_area_rows();

    for (offset, what) in [
        (0u16, "two narrow characters"),
        (1, "a natively-wide emoji"),
        (2, "an emoji-presentation sequence"),
    ] {
        let y = content_first_row as u16 + offset;
        assert_eq!(
            harness.get_cell(x, y).as_deref(),
            Some("e"),
            "row with {what}: content column 7 must hold `e`, and the row must \
             be drawn there as the others are"
        );
        assert_eq!(
            harness.get_cell_style(x, y).and_then(|s| s.bg),
            Some(RULER_BG),
            "row with {what}: the ruler must mark content column 7"
        );
    }
}
