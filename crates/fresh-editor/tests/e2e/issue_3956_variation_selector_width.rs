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

/// A 1-based content column as a screen x: the gutter (read off the caret at
/// `Home`) plus `column - 1`. Most callers here have no ruler configured.
fn content_x(harness: &mut EditorTestHarness, column: u16) -> u16 {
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

    let x = content_x(&mut harness, 7);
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

/// Replace the row the caret is on with `text`, and report the cell the test
/// backend holds at content column `col` afterwards.
fn retype_row_and_read(harness: &mut EditorTestHarness, text: &str, col: u16) -> String {
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::End, KeyModifiers::SHIFT).unwrap();
    harness.type_text(text).unwrap();
    harness.render().unwrap();
    let x = content_x(harness, col + 1);
    let (_, y) = harness.screen_cursor_position();
    harness.get_cell(x, y).unwrap_or_default()
}

/// The editor must send a terminal nothing about the cells a wide glyph
/// covers — the terminal drew the glyph over them when it advanced two
/// columns, so a write aimed at one arrives past the glyph and pushes the
/// rest of the row along.
///
/// **Why a stale character is the right observation.** The test backend
/// models a terminal that does not know a glyph covers two cells, and it is
/// filled from the frame diff, so a cell the editor declines to send keeps
/// whatever it held before. A real terminal has the glyph's own second half
/// there instead. So "the character from the previous frame is still in the
/// test backend" is exactly "nothing was sent for that cell", and the
/// natively-wide `U+1F600` — which has always been skipped — is the control
/// for what that looks like.
///
/// This is the only test that covers the frame pass being wired into
/// `Editor::render`; the pass's own behaviour is a unit test on
/// `fresh_editor_core::wide_cells`, and the shift it prevents happens in the
/// byte stream, which no harness here can observe.
#[test]
fn nothing_is_sent_for_the_cell_an_emoji_presentation_glyph_covers() {
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();
    let _fixture = harness.load_buffer_from_text("abXYZW\nabXYZW\n").unwrap();
    harness.render().unwrap();

    // Control: the row becomes a natively-wide emoji, whose second cell has
    // always been left alone, so content column 3 keeps the `Y`.
    assert_eq!(
        retype_row_and_read(&mut harness, "ab\u{1F600}cd", 3),
        "Y",
        "control row: nothing may be sent for the cell `U+1F600` covers"
    );

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    assert_eq!(
        retype_row_and_read(&mut harness, "ab\u{26A0}\u{FE0F}cd", 3),
        "Y",
        "nothing may be sent for the cell `U+26A0 U+FE0F` covers either — a \
         blank sent there lands past the glyph and shifts the rest of the row"
    );
}

/// A press on either half of a wide glyph puts the caret before the glyph,
/// never between the codepoints that make it up — so typing lands in front of
/// it and the glyph comes through whole.
///
/// A press is resolved through the row's per-visual-column map, and that map
/// used to attribute the glyph's second cell to whichever codepoint had
/// widened it — for `⚠️` that is the selector, a byte *inside* the cluster.
/// Typing there wrote between the base and its selector: the glyph lost its
/// emoji presentation and an orphan selector was left behind. The natively
/// wide `U+1F600`, one codepoint, is the control for what should happen.
#[test]
fn a_press_on_the_second_half_of_a_glyph_types_before_it() {
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();
    let _fixture = harness
        .load_buffer_from_text("ab\u{1F600}cd\nab\u{26A0}\u{FE0F}cd\n")
        .unwrap();
    harness.render().unwrap();

    let (content_first_row, _) = harness.content_area_rows();
    for (offset, glyph, what) in [
        (0u16, "\u{1F600}", "a natively-wide emoji"),
        (1, "\u{26A0}\u{FE0F}", "an emoji-presentation sequence"),
    ] {
        let y = content_first_row as u16 + offset;
        // Content column 3 is the glyph's second cell.
        let second_half = content_x(&mut harness, 4);
        harness.mouse_click(second_half, y).unwrap();
        harness.type_text("x").unwrap();
        harness.render().unwrap();

        // The press resolves to the whole glyph, so the caret sits before it
        // and the typed character takes content column 2, pushing the glyph
        // along to column 3 — intact.
        let typed_x = content_x(&mut harness, 3);
        assert_eq!(
            harness.get_cell(typed_x, y).as_deref(),
            Some("x"),
            "row with {what}: a press on the glyph's second cell must put the \
             caret before the whole glyph"
        );
        assert_eq!(
            harness.get_cell(typed_x + 1, y).as_deref(),
            Some(glyph),
            "row with {what}: the glyph must come through typing whole, not \
             split between its base and its selector"
        );
    }
}
