//! E2E: a soft-wrapped row that does not fill the pane and carries a
//! whole-row background has its trailing columns painted with that
//! background. Those fill cells are not the row's content: a click on one
//! belongs past the row's last character, where `End` and a click further
//! right go.
//!
//! The fixture here is a diff's `+` line, which gets its background from core
//! syntect highlighting (`syntax_extend_bg`). A live-diff
//! `extend_to_line_end` overlay reaches the same defect by the same route —
//! `resolve_tail_fill` resolves both layers into one `source_byte` — but this
//! test does not exercise the overlay branch, and nothing here should be read
//! as covering it.
//!
//! They used to carry the row's last character's own byte, which read as a
//! content cell, so the row's content end jumped to its full rendered width
//! and a click on the fill resolved back onto that character — the
//! one-character-short placement #4068 exists to fix, un-fixed for this row
//! (issue #4075).
//!
//! Everything is read off the screen: the row as drawn, the background of the
//! cell past its text, where the caret lands and where a typed character
//! shows up.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use tempfile::TempDir;

/// Full-width characters, two columns each: a run with no whitespace in it, so
/// the wrap has to break the row inside the run, and a row whose last glyph
/// needs two columns leaves one spare when an odd number is left over.
fn wide_run() -> String {
    "あいうえおかきくけこ".repeat(12)
}

fn screen(h: &EditorTestHarness) -> String {
    h.screen_to_string()
}

fn cell(h: &EditorTestHarness, x: u16, y: u16) -> String {
    h.buffer()
        .cell((x, y))
        .map(|c| c.symbol().to_string())
        .unwrap_or_default()
}

/// Open a `.diff` whose one `+` line is `wide_run()`, with wrap on, in a pane
/// `width` columns across. Plugins stay off (the `HarnessOptions` default), so
/// the background under test is the one core syntect highlighting paints and
/// no plugin overlay can mask it.
fn diff_harness(width: u16) -> (EditorTestHarness, TempDir) {
    let dir = TempDir::new().unwrap();
    let path = dir.path().join("wide.diff");
    std::fs::write(
        &path,
        format!("--- a/x\n+++ b/x\n@@ -1 +1 @@\n+{}\n", wide_run()),
    )
    .unwrap();

    let mut config = Config::default();
    config.editor.line_wrap = true;
    let mut h = EditorTestHarness::create(
        width,
        16,
        HarnessOptions::new()
            .with_full_grammar_registry()
            .with_config(config),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.render().unwrap();
    (h, dir)
}

/// The pane width the fixture is read in.
///
/// A soft-wrapped row normally fills the pane exactly, which leaves no
/// trailing columns to fill and nothing past the row's text to click. The one
/// case that leaves a column over is a row whose last glyph is full-width with
/// an odd number of columns left: the glyph cannot fit, so the row ends one
/// column short. That makes the width load-bearing — it has to leave the
/// content area (pane width, less this fixture's one-digit gutter and the
/// reserved scrollbar column) an odd number of columns wide.
///
/// Derived for this fixture rather than computed, so a gutter change (a git
/// gutter, fold indicators, a file long enough for two-digit line numbers)
/// would move it off the case. `last_glyph_and_fill` and the assertion below
/// state that premise and fail loudly with the screen if it ever stops
/// holding, rather than passing on a row with no fill at all.
const WIDTH: u16 = 62;

/// Screen row of the `+` line's first row — the one the marker is on — found
/// by the first full-width character on screen.
fn marker_row(h: &EditorTestHarness) -> u16 {
    let area = h.buffer().area;
    for y in 0..area.height {
        for x in 0..area.width {
            if cell(h, x, y) == "あ" {
                return y;
            }
        }
    }
    panic!("the wide run is not on screen:\n{}", screen(h));
}

/// Where a row's text starts: the first non-blank cell after the gutter's
/// separator, which is the last one on the row.
fn text_start(h: &EditorTestHarness, y: u16) -> u16 {
    let area = h.buffer().area;
    let separator = (0..area.width)
        .rev()
        .find(|&x| cell(h, x, y) == "│")
        .unwrap_or_else(|| panic!("row {y} has no gutter separator:\n{}", screen(h)));
    (separator + 1..area.width)
        .find(|&x| !cell(h, x, y).trim().is_empty())
        .unwrap_or_else(|| panic!("row {y} has no text:\n{}", screen(h)))
}

/// The row's last drawn glyph, and the trailing cell the row background is
/// painted into past it.
///
/// The fill is told from the row's text by its symbol: a full-width glyph
/// occupies two cells and the renderer leaves the second blank, so the last
/// cell carrying the row's background with nothing drawn in it, past the last
/// glyph's own pair of cells, is the fill.
fn last_glyph_and_fill(h: &EditorTestHarness, y: u16) -> (u16, u16) {
    // Short of the last column, which the scrollbar reserves: a scrollbar
    // glyph read as the row's last would make the premise assertion below
    // fail while pointing at the row background instead.
    let content = h.buffer().area.width.saturating_sub(1);
    let wash = h.get_cell_style(text_start(h, y), y).and_then(|s| s.bg);
    let last_glyph = (0..content)
        .rev()
        .find(|&x| !cell(h, x, y).trim().is_empty())
        .unwrap_or_else(|| panic!("row {y} has no glyph:\n{}", screen(h)));
    let fill = (0..content)
        .rev()
        .find(|&x| {
            cell(h, x, y).trim().is_empty() && h.get_cell_style(x, y).and_then(|s| s.bg) == wash
        })
        .unwrap_or_else(|| {
            panic!(
                "row {y} has no cell carrying the row background past its text \
                 — the fixture does not reproduce a short overlaid row:\n{}",
                screen(h)
            )
        });
    (last_glyph, fill)
}

/// A click on the trailing cell a diff row's background is painted into goes
/// where that row's own `End` goes: past the row's last character.
///
/// The row is soft-wrapped inside a run, so the position past its last
/// character is the first byte of the row below and the row's own end. The
/// fill cells carried that last character's own byte, which read as content,
/// so the row's content end covered them and a click on one resolved back
/// onto the character (issue #4075).
#[test]
fn a_click_on_a_wrapped_diff_rows_tail_fill_goes_where_end_does() {
    let (mut h, _dir) = diff_harness(WIDTH);
    // The first continuation row of the `+` line: wrapped inside the run, so
    // the position past its last character is a place of its own.
    let y = marker_row(&h) + 1;
    let x0 = text_start(&h, y);
    let (last_glyph, fill) = last_glyph_and_fill(&h, y);
    // The fill is past the last glyph's own two cells, so it really is a cell
    // past the row's text and not the glyph's own continuation cell.
    assert!(
        fill > last_glyph + 1,
        "the row's background is not painted past its text, so there is \
         nothing past it to click:\n{}",
        screen(&h)
    );

    // Where the row's own `End` leaves the caret: one cell past its text.
    h.mouse_click(x0, y).unwrap();
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    let end_caret = h.screen_cursor_position();
    assert_eq!(
        end_caret,
        (last_glyph + 1 + 1, y),
        "End is not one cell past the row's last character:\n{}",
        screen(&h)
    );

    // The same cell, reached by clicking the fill.
    h.mouse_click(fill, y).unwrap();
    h.render().unwrap();
    assert_eq!(
        h.screen_cursor_position(),
        end_caret,
        "a click on the row's tail fill did not go where End does:\n{}",
        screen(&h)
    );

    // And a character typed there goes after the row's last character: the
    // row keeps its glyphs and the row below opens with it.
    let kept: Vec<String> = (x0..=last_glyph).map(|x| cell(&h, x, y)).collect();
    h.type_text("X").unwrap();
    h.render().unwrap();
    let now: Vec<String> = (x0..=last_glyph).map(|x| cell(&h, x, y)).collect();
    assert_eq!(now, kept, "the row's own text changed:\n{}", screen(&h));
    assert_eq!(
        cell(&h, x0, y + 1),
        "X",
        "X does not open the row below:\n{}",
        screen(&h)
    );
}
