//! The Rendered view draws a table's column alignment.
//!
//! In the usability study a writer set `|:---|---:|` to right-align a column
//! of numbers, the way the PDF then drew it. On screen the numbers stayed
//! left-aligned, and the colons poked out of the rule under the header as
//! stray `:` glyphs.
//!
//! These suites need the full grammar registry: the table classification
//! comes from the Markdown grammar.

#[cfg(feature = "plugins")]
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
#[cfg(feature = "plugins")]
use crossterm::event::{KeyCode, KeyModifiers};

#[cfg(feature = "plugins")]
const DOC: &str = "Intro.\n\n| Name | Score | Grade |\n|:-----|------:|:-----:|\n| Ann | 7 | A |\n| Bartholomew | 1234 | B |\n\nAfter.\n";

#[cfg(feature = "plugins")]
fn rendered(md: &str) -> (EditorTestHarness, tempfile::TempDir) {
    rendered_until(md, 100, "│ Bartholomew │")
}

/// `md` in the Rendered view in a window `width` columns wide, once `ready`
/// is on screen.
#[cfg(feature = "plugins")]
fn rendered_until(md: &str, width: u16, ready: &str) -> (EditorTestHarness, tempfile::TempDir) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins = root.join("plugins");
    std::fs::create_dir(&plugins).unwrap();
    copy_plugin(&plugins, "markdown_compose");
    copy_plugin_lib(&plugins);
    let path = root.join("t.md");
    std::fs::write(&path, md).unwrap();
    let mut h = EditorTestHarness::create(
        width,
        30,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry(),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.render().unwrap();
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text("Markdown: Rendered View").unwrap();
    h.wait_for_screen_contains("Markdown: Rendered View")
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_for_prompt_closed().unwrap();
    // The cursor on the first line, away from the table, which then
    // draws as it reads.
    h.wait_until(|h| h.screen_to_string().contains(ready))
        .unwrap();
    (h, temp_dir)
}

/// The cells of the row holding `needle`, between its `│` dividers.
#[cfg(feature = "plugins")]
fn cells(screen: &str, needle: &str) -> Vec<String> {
    let row = screen
        .lines()
        .find(|l| l.contains(needle))
        .unwrap_or_else(|| panic!("{needle:?} not on screen:\n{screen}"));
    let inner: Vec<&str> = row.split('│').collect();
    inner[1..inner.len() - 1]
        .iter()
        .map(|c| c.to_string())
        .collect()
}

#[cfg(feature = "plugins")]
#[test]
fn a_table_draws_its_columns_aligned_and_its_rule_without_colons() {
    let (h, _tmp) = rendered(DOC);
    let screen = h.screen_to_string();

    let rule = screen
        .lines()
        .find(|l| l.contains('├'))
        .unwrap_or_else(|| panic!("no rule under the header:\n{screen}"));
    assert!(
        !rule.contains(':'),
        "the rule under the header: {rule:?}\n{screen}"
    );

    let ann = cells(&screen, "Ann");
    // `:---`: the start of the cell.
    assert!(ann[0].starts_with(" Ann "), "{ann:?}");
    // `---:`: the end of the cell, one blank from the divider.
    assert!(
        ann[1].ends_with(" 7 ") && ann[1].starts_with("  "),
        "{ann:?}"
    );
    // `:-:`: as many blanks either side, give or take one.
    let lead = ann[2].len() - ann[2].trim_start().len();
    let trail = ann[2].len() - ann[2].trim_end().len();
    assert!(lead.abs_diff(trail) <= 1 && lead > 1, "{ann:?}");

    // Every row of a column is the same width, so the frame holds.
    let bart = cells(&screen, "Bartholomew");
    for (a, b) in ann.iter().zip(&bart) {
        assert_eq!(a.chars().count(), b.chars().count(), "{ann:?} vs {bart:?}");
    }
    assert!(bart[1].ends_with(" 1234 "), "{bart:?}");
}

/// A cell written against its closing pipe, and a long cell that has to
/// wrap: the short columns keep their width and their alignment. In the
/// study's document `| Shade|` was measured one column short, so it wrapped
/// as `Shad`/`e` and its row lost its alignment; and a long description
/// beside them shrank `Water` and `Sun` in proportion until they wrapped
/// too.
#[cfg(feature = "plugins")]
#[test]
fn short_columns_keep_their_width_beside_a_long_cell() {
    let md = "Intro.\n\n| Plant | Water | Sun |\n|:------|------:|:---:|\n\
              | Fern  |    10 | Shade|\n\
              | Rosemary, the evergreen herb of remembrance and of the kitchen garden | 3 | Full |\n\
              \nAfter.\n";
    // `│ Fern` is the drawn table's: the source's pipes are `|`.
    let (h, _tmp) = rendered_until(md, 80, "│ Fern");
    let screen = h.screen_to_string();

    let header = cells(&screen, "Plant");
    assert_eq!(header[1].trim(), "Water", "{header:?}\n{screen}");
    assert_eq!(header[2].trim(), "Sun", "{header:?}\n{screen}");

    let fern = cells(&screen, "Fern");
    assert_eq!(fern[2].trim(), "Shade", "{fern:?}\n{screen}");
    assert!(fern[1].ends_with(" 10 "), "{fern:?}");

    // The long cell wraps, and its row's short cells keep their alignment.
    let rosemary = cells(&screen, "Rosemary");
    assert!(rosemary[1].ends_with(" 3 "), "{rosemary:?}\n{screen}");
    let lead = rosemary[2].len() - rosemary[2].trim_start().len();
    let trail = rosemary[2].len() - rosemary[2].trim_end().len();
    assert!(lead.abs_diff(trail) <= 1, "{rosemary:?}");
    assert!(
        !screen
            .lines()
            .any(|l| l.contains("Rosemary") && l.contains("kitchen garden")),
        "the long cell wraps:\n{screen}"
    );
}
