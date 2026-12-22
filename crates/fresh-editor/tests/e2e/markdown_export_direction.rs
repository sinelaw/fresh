//! E2E: an export reads the way the file is set to in the editor.
//!
//! View ▸ Bidirectional Text ▸ Document Direction sets the way a file
//! reads. In the study, a writer set a Hebrew letter to right to left, and
//! the exported page came out left to right: the export went by the
//! letter's words alone, which the English names in it outweighed.
#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::keybindings::Action;

#[test]
fn the_export_reads_the_way_the_file_is_set_to() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    // Words that read left to right, so only the file's setting makes the
    // page right to left.
    let path = root.join("doc.md");
    std::fs::write(&path, "# Northwind Readers\n\nQ3 report, version 2.\n").unwrap();

    let mut h = EditorTestHarness::create(
        120,
        40,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("Northwind").unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::BidiParagraphRtl);

    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    // HTML is the format the dialog starts on. Tab to its Export button.
    for _ in 0..30 {
        if h.screen_to_string().contains("▸ [ Export ]") {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains("▸ [ Export ]").unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();

    let out = root.join("doc.html");
    h.wait_until(|_| std::fs::read_to_string(&out).is_ok_and(|s| s.contains("</html>")))
        .unwrap();
    let page = std::fs::read_to_string(&out).unwrap();
    let html = page.lines().find(|l| l.starts_with("<html")).unwrap();
    assert!(
        html.contains(r#"dir="rtl""#),
        "the page reads right to left: {html}"
    );
}
