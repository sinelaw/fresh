//! Go to Line in the rendered view puts the target in the middle of the
//! pane, counting the rows the view draws, not the source's lines.
//!
//! The jump centred by an estimate that knows nothing of decorations — a
//! table's border rows, a picture — and then held the view, so with enough
//! of them above the target it was left below the bottom of the pane (the
//! usability study's "Ctrl+G puts the line at the very bottom", or off it).

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

const HEIGHT: u16 = 30;

fn document() -> (String, usize) {
    let mut md = String::from("# Report\n\n");
    for t in 1..=8 {
        md.push_str(&format!("## Table {t}\n\n| Group | Minutes |\n|---|---|\n"));
        for r in 1..=4 {
            md.push_str(&format!("| Row {r} | {} |\n", r * 10));
        }
        md.push('\n');
    }
    let target = md.lines().count() + 1;
    md.push_str("## Target heading\n\nThe text after the tables.\n\n");
    for p in 1..=20 {
        md.push_str(&format!("Closing paragraph {p}.\n\n"));
    }
    (md, target)
}

#[test]
fn go_to_line_in_the_rendered_view_centres_the_drawn_rows() {
    let (md, target) = document();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins = root.join("plugins");
    std::fs::create_dir(&plugins).unwrap();
    copy_plugin(&plugins, "markdown_compose");
    copy_plugin_lib(&plugins);
    let path = root.join("tables.md");
    std::fs::write(&path, &md).unwrap();
    let mut h = EditorTestHarness::create(
        100,
        HEIGHT,
        HarnessOptions::new()
            .with_working_dir(root)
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
    // The tables are framed: their borders are rows the source does not have.
    h.wait_until(|h| h.screen_to_string().contains('┌'))
        .unwrap();

    h.send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text(&target.to_string()).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_for_prompt_closed().unwrap();

    // Settled: the frames below the jump have arrived and been placed.
    h.wait_until_stable(|h| h.screen_to_string().contains("Target heading"))
        .unwrap();
    let screen = h.screen_to_string();
    let row = screen
        .lines()
        .position(|l| l.contains("Target heading"))
        .unwrap();
    let middle = HEIGHT as usize / 2;
    assert!(
        row.abs_diff(middle) <= 3,
        "the target is drawn near the middle (row {middle}), not at row {row}:\n{screen}"
    );
}
