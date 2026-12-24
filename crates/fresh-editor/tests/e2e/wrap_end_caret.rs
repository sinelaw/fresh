//! E2E: `End` on a row that a soft wrap broke inside a run with no whitespace
//! in it — Japanese or Chinese text, a token longer than the row — puts the
//! caret past the row's last character, where text typed next goes after it.
//!
//! The position past that character is also the first byte of the row below,
//! which draws it. `End` used to stop one character short so the caret would
//! not jump to the next row, and a character typed there landed before the
//! row's last character instead of after it.
//!
//! Everything is read off the screen: the rows as drawn, where a typed
//! character shows up in them, and where the caret is drawn.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use unicode_width::UnicodeWidthStr;

/// Fifty letters with no space: longer than a row, so word wrap has to break
/// it inside the token.
fn token() -> String {
    "abcdefghij".repeat(5)
}

/// Forty full-width characters with no space: 80 columns, so the paragraph
/// wraps inside the run.
fn japanese() -> String {
    "あいうえおかきくけこ".repeat(4)
}

fn harness() -> EditorTestHarness {
    let mut config = Config::default();
    config.editor.line_wrap = true;
    EditorTestHarness::with_config(40, 12, config).unwrap()
}

fn cell(h: &EditorTestHarness, x: u16, y: u16) -> String {
    h.buffer()
        .cell((x, y))
        .map(|c| c.symbol().to_string())
        .unwrap_or_default()
}

/// The cell the text starts at: its first character's column and row. Found
/// by its first two characters, so a letter in the tab bar is not taken for
/// it.
fn text_origin(h: &EditorTestHarness, text: &str) -> (u16, u16) {
    let mut chars = text.chars();
    let first = chars.next().unwrap();
    let second = chars.next().unwrap().to_string();
    let width = unicode_width::UnicodeWidthChar::width(first).unwrap() as u16;
    let first = first.to_string();
    let area = h.buffer().area;
    for y in 0..area.height {
        for x in 0..area.width.saturating_sub(width) {
            if cell(h, x, y) == first && cell(h, x + width, y) == second {
                return (x, y);
            }
        }
    }
    panic!("text not on screen:\n{}", h.screen_to_string());
}

/// The text drawn on screen row `y` from column `x0`: the characters up to
/// the first blank cell (none of the texts here has a space in it) or the
/// scrollbar's column.
fn row_text(h: &EditorTestHarness, x0: u16, y: u16) -> String {
    let last = h.buffer().area.width.saturating_sub(1);
    let mut out = String::new();
    let mut x = x0;
    while x < last {
        let s = cell(h, x, y);
        if s.trim().is_empty() {
            break;
        }
        x += s.width().max(1) as u16;
        out.push_str(&s);
    }
    out
}

/// Type `text`, go to its start and render. Returns the harness, where the
/// text starts on screen, and the first two rows as drawn.
fn typed(text: &str) -> (EditorTestHarness, (u16, u16), String, String) {
    let mut h = harness();
    h.type_text(text).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.render().unwrap();
    let (x0, y0) = text_origin(&h, text);
    let first = row_text(&h, x0, y0);
    let second = row_text(&h, x0, y0 + 1);
    assert!(
        !first.is_empty() && !second.is_empty() && first.len() < text.len(),
        "the text does not wrap:\n{}",
        h.screen_to_string()
    );
    (h, (x0, y0), first, second)
}

fn press(h: &mut EditorTestHarness, key: KeyCode) {
    h.send_key(key, KeyModifiers::NONE).unwrap();
}

/// After `X` is typed, the first row is drawn as it was and the second row
/// opens with `X` followed by what opened it before: `X` went after the first
/// row's last character.
fn assert_x_follows_the_first_row(
    h: &mut EditorTestHarness,
    origin: (u16, u16),
    first: &str,
    second: &str,
) {
    let (x0, y0) = origin;
    h.type_text("X").unwrap();
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert_eq!(
        row_text(h, x0, y0),
        first,
        "the first row changed:\n{screen}"
    );
    let head: String = second.chars().take(3).collect();
    assert!(
        row_text(h, x0, y0 + 1).starts_with(&format!("X{head}")),
        "X does not open the second row:\n{screen}"
    );
}

/// The caret is drawn on the first row, one cell past its last character.
fn assert_caret_past_the_first_row(h: &mut EditorTestHarness, origin: (u16, u16), first: &str) {
    let (x0, y0) = origin;
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert_eq!(
        h.screen_cursor_position(),
        (x0 + first.width() as u16, y0),
        "the caret is not right after the first row's last character:\n{screen}"
    );
}

#[test]
fn end_goes_past_the_last_character_of_a_row_wrapped_inside_a_token() {
    let (mut h, origin, first, second) = typed(&token());
    press(&mut h, KeyCode::End);
    assert_caret_past_the_first_row(&mut h, origin, &first);
    assert_x_follows_the_first_row(&mut h, origin, &first, &second);
}

#[test]
fn end_goes_past_the_last_character_of_a_row_of_japanese_text() {
    let (mut h, origin, first, second) = typed(&japanese());
    press(&mut h, KeyCode::End);
    assert_caret_past_the_first_row(&mut h, origin, &first);
    assert_x_follows_the_first_row(&mut h, origin, &first, &second);
}

/// A click to the right of such a row's content goes where `End` does.
///
/// The cell clicked is the first one past the row's text: these rows fill the
/// pane, so it is the only one there is, with the scrollbar in the column
/// after it. A click one column further left lands ON the row's last
/// character, where the caret belongs before that character and not past it.
#[test]
fn a_click_past_the_rows_content_goes_where_end_does() {
    for text in [token(), japanese()] {
        let (mut h, origin, first, second) = typed(&text);
        let width = h.buffer().area.width;
        assert_eq!(
            origin.0 + first.width() as u16,
            width - 2,
            "the row does not end one cell before the scrollbar:\n{}",
            h.screen_to_string()
        );
        h.mouse_click(width - 2, origin.1).unwrap();
        assert_caret_past_the_first_row(&mut h, origin, &first);
        assert_x_follows_the_first_row(&mut h, origin, &first, &second);
    }
}

/// From the end of the row, `Home` goes to the start of that row, not of the
/// row below.
#[test]
fn home_from_the_end_of_a_wrapped_row_stays_on_it() {
    let (mut h, (x0, y0), first, _) = typed(&token());
    press(&mut h, KeyCode::End);
    press(&mut h, KeyCode::Home);
    h.type_text("Y").unwrap();
    h.render().unwrap();
    let head: String = first.chars().take(5).collect();
    assert!(
        row_text(&h, x0, y0).starts_with(&format!("Y{head}")),
        "Y does not open the first row:\n{}",
        h.screen_to_string()
    );
}

/// A second `End` goes on to the end of the next row.
#[test]
fn a_second_end_goes_to_the_end_of_the_next_row() {
    let (mut h, (x0, y0), first, second) = typed(&token());
    press(&mut h, KeyCode::End);
    press(&mut h, KeyCode::End);
    h.type_text("Z").unwrap();
    h.render().unwrap();
    let screen = h.screen_to_string();
    assert_eq!(row_text(&h, x0, y0), first, "{screen}");
    assert_eq!(row_text(&h, x0, y0 + 1), format!("{second}Z"), "{screen}");
}

/// Down and back Up keeps the column past the row's end: the cursor comes
/// back to the end of the first row, not onto its last character.
#[test]
fn up_and_down_keep_the_column_past_the_rows_end() {
    let text = format!("{}\n{}", token(), token());
    let mut h = harness();
    h.type_text(&text).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.render().unwrap();
    let origin = text_origin(&h, &text);
    let first = row_text(&h, origin.0, origin.1);
    let second = row_text(&h, origin.0, origin.1 + 1);
    press(&mut h, KeyCode::End);
    press(&mut h, KeyCode::Down);
    press(&mut h, KeyCode::Up);
    assert_caret_past_the_first_row(&mut h, origin, &first);
    assert_x_follows_the_first_row(&mut h, origin, &first, &second);
}

/// A Right step from the end of the row is past the next row's first
/// character: the end-of-row placement does not outlive the position.
#[test]
fn right_from_the_end_of_a_wrapped_row_is_on_the_next_row() {
    let (mut h, (x0, y0), first, second) = typed(&token());
    press(&mut h, KeyCode::End);
    press(&mut h, KeyCode::Right);
    h.type_text("X").unwrap();
    h.render().unwrap();
    let screen = h.screen_to_string();
    let mut chars = second.chars();
    let opener = chars.next().unwrap();
    let rest: String = chars.take(3).collect();
    assert_eq!(row_text(&h, x0, y0), first, "{screen}");
    assert!(
        row_text(&h, x0, y0 + 1).starts_with(&format!("{opener}X{rest}")),
        "X is not after the second row's first character:\n{screen}"
    );
}

/// A row that word wrap broke after a space is not one of these: `End` keeps
/// the caret on the row, as before.
#[test]
fn a_row_wrapped_after_a_space_keeps_the_caret_on_it() {
    let words = "lorem ipsum dolor sit amet consectetur adipiscing elit sed do";
    let mut h = harness();
    h.type_text(words).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.render().unwrap();
    let (_, y0) = text_origin(&h, words);
    press(&mut h, KeyCode::End);
    h.render().unwrap();
    assert_eq!(h.screen_cursor_position().1, y0, "{}", h.screen_to_string());
}

/// `Up` alone from the end of a run-wrapped row moves up, not sideways.
///
/// The row above the caret's row is off the rendered rows here, so the
/// wrap-aware fallback runs and resolves the caret's row itself. Resolved by
/// the byte alone that is the row *below* — the row that draws it — whose
/// start is non-zero, so the start-of-buffer bail was skipped and the cursor
/// stepped one column left instead of moving up.
#[test]
fn up_from_the_end_of_the_first_rendered_row_goes_up_not_sideways() {
    let (mut h, (x0, y0), first, _) = typed(&token());
    press(&mut h, KeyCode::End);
    assert_caret_past_the_first_row(&mut h, (x0, y0), &first);
    press(&mut h, KeyCode::Up);
    h.render().unwrap();
    assert_eq!(
        h.screen_cursor_position(),
        (x0, y0),
        "Up from the first row's end did not reach the start of the buffer:\n{}",
        h.screen_to_string()
    );
}

/// A drag past a row's content leaves the caret where a click there does.
/// The drag sets its goal column from the byte's drawn column, which for the
/// contested end is the row below's column 0, so the caret was painted at the
/// start of the row below while the selection still ended at this row's edge.
#[test]
fn a_drag_past_the_rows_content_draws_the_caret_where_a_click_does() {
    let (mut h, origin, first, _) = typed(&token());
    let width = h.buffer().area.width;
    h.mouse_drag(origin.0, origin.1, width - 2, origin.1)
        .unwrap();
    assert_caret_past_the_first_row(&mut h, origin, &first);
}
