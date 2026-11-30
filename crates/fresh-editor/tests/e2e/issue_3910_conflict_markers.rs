//! Regression test for <https://github.com/sinelaw/fresh/issues/3910>:
//!
//! Conflict marker lines were parsed by the file's grammar. In a shell
//! script the `'` of `>>>>>>> branch 'topic'` opened a string and
//! `<<<<<<<` a here-document, so the comments in the conflict's later
//! sides, and the code after it, lost their colours.
//!
//! Asserted from the rendered screen: every side's comment, and the one
//! after the conflict, is drawn like the first side's, and the marker lines
//! have a colour of their own.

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
    let buf = harness.buffer();
    for y in 0..buf.area.height {
        let row: String = (0..buf.area.width).map(|x| buf[(x, y)].symbol()).collect();
        if let Some(col) = row.find(line) {
            let rest = &row[col + line.len()..];
            if rest.trim().is_empty() {
                return harness.get_cell_style(col as u16, y).and_then(|s| s.fg);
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
}
