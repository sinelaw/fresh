//! In the rendered view a heading's `## ` is hidden, so the first cell of
//! its row is both the line's start and the first letter drawn. A cursor
//! moving there goes past the markup, so typing goes into the heading. The
//! end of a selection stops before it: in the usability study, Shift+Down
//! over three rows took the next heading's hidden `## ` with them, and the
//! text typed over the selection silently turned the heading into a
//! paragraph.

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

const DOC: &str = "# Report\n\nFirst paragraph line.\n\nSecond paragraph line.\n\n## Results\n\nThe results were good.\n";

fn rendered(md: &str) -> (EditorTestHarness, tempfile::TempDir) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins = root.join("plugins");
    std::fs::create_dir(&plugins).unwrap();
    copy_plugin(&plugins, "markdown_compose");
    copy_plugin_lib(&plugins);
    let path = root.join("r.md");
    std::fs::write(&path, md).unwrap();
    let mut h = EditorTestHarness::create(
        100,
        24,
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
    // The heading's markup is hidden while the cursor is elsewhere.
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Results") && !s.contains("## Results")
    })
    .unwrap();
    (h, temp_dir)
}

/// To the start of "Second paragraph line.": four rows down.
fn to_second_paragraph(h: &mut EditorTestHarness) {
    for _ in 0..4 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
}

#[test]
fn a_selection_down_onto_a_heading_stops_before_its_hidden_markup() {
    let (mut h, _dir) = rendered(DOC);
    to_second_paragraph(&mut h);
    h.send_key(KeyCode::Down, KeyModifiers::SHIFT).unwrap();
    h.send_key(KeyCode::Down, KeyModifiers::SHIFT).unwrap();
    h.type_text("X").unwrap();
    let text = h.get_buffer_content().unwrap();
    assert!(
        text.contains("## Results"),
        "the heading keeps its `## `:\n{text}"
    );
    assert!(!text.contains("Second paragraph line."), "{text}");
}

#[test]
fn a_cursor_down_onto_a_heading_goes_into_its_text() {
    let (mut h, _dir) = rendered(DOC);
    to_second_paragraph(&mut h);
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.type_text("Y").unwrap();
    let text = h.get_buffer_content().unwrap();
    assert!(
        text.contains("## YResults"),
        "typing goes into the heading:\n{text}"
    );
}
