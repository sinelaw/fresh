//! Regression test for <https://github.com/sinelaw/fresh/issues/3910>:
//!
//! Conflict marker lines were parsed by the file's grammar. In a shell
//! script the `'` of `>>>>>>> branch 'topic'` opened a string and
//! `<<<<<<<` a here-document, so the comments in the conflict's later
//! sides, and the code after it, lost their colours.
//!
//! Asserted from the rendered screen: every side's comment, and the one
//! after the conflict, is drawn like the first side's, and the marker lines
//! have a colour of their own. Each side's rows are washed, to the row's
//! end, with a background of their own.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use ratatui::style::Color;
use tempfile::TempDir;

const CONTENT: &str = "\
x=1
<<<<<<< HEAD
# ours
||||||| merged common ancestors
# base
=======
# theirs
>>>>>>> branch 'topic'
# after
";

/// The foreground of the first cell of the screen row whose text starts
/// with `line` (after the gutter).
fn fg_of(harness: &EditorTestHarness, line: &str) -> Option<Color> {
    style_at(harness, line, 0).and_then(|s| s.fg)
}

/// The background of the row whose text is `line`, `past` columns after
/// its text ends: the part of the row a wash fills.
fn bg_past(harness: &EditorTestHarness, line: &str, past: usize) -> Option<Color> {
    style_at(harness, line, line.len() + past).and_then(|s| s.bg)
}

/// The style of the cell `offset` columns into the screen row whose text
/// is `line` (after the gutter).
fn style_at(
    harness: &EditorTestHarness,
    line: &str,
    offset: usize,
) -> Option<ratatui::style::Style> {
    let buf = harness.buffer();
    for y in 0..buf.area.height {
        let row: String = (0..buf.area.width).map(|x| buf[(x, y)].symbol()).collect();
        if let Some(col) = row.find(line) {
            let rest = &row[col + line.len()..];
            if rest.trim().is_empty() {
                return harness.get_cell_style((col + offset) as u16, y);
            }
        }
    }
    panic!("never found {line:?} on screen");
}

#[test]
fn test_conflict_markers_do_not_break_highlighting() {
    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("script.sh");
    std::fs::write(&file_path, CONTENT).unwrap();

    let mut harness =
        EditorTestHarness::create(100, 20, HarnessOptions::new().with_full_grammar_registry())
            .unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();
    harness.wait_for_screen_contains("# after").unwrap();

    let comment = fg_of(&harness, "# ours");
    for line in ["# base", "# theirs", "# after"] {
        assert_eq!(fg_of(&harness, line), comment, "{line:?} is a comment");
    }

    let marker = fg_of(&harness, "<<<<<<< HEAD");
    assert_ne!(marker, comment, "markers are not coloured as comments");
    for line in [
        "||||||| merged common ancestors",
        "=======",
        ">>>>>>> branch 'topic'",
    ] {
        assert_eq!(fg_of(&harness, line), marker, "{line:?} is a marker");
    }

    // Each side washes its rows to their end, each with its own
    // background, none of them the background of a row outside the
    // conflict.
    let outside = bg_past(&harness, "# after", 5);
    let ours = bg_past(&harness, "# ours", 5);
    let base = bg_past(&harness, "# base", 5);
    let theirs = bg_past(&harness, "# theirs", 5);
    for (side, bg) in [("ours", ours), ("base", base), ("theirs", theirs)] {
        assert_ne!(bg, outside, "{side} is washed");
    }
    assert_ne!(ours, base);
    assert_ne!(ours, theirs);
    assert_ne!(base, theirs);
    assert_eq!(
        style_at(&harness, "# ours", 0).and_then(|s| s.bg),
        ours,
        "a side's text sits on its wash"
    );
}
