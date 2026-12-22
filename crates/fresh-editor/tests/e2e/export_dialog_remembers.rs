//! E2E: the Export dialog keeps what was chosen in it, and shows the
//! shortcut every terminal sends.
//!
//! In the study, Cancel forgot the format and style, Save to went back to
//! the document's name on each open, and the only shortcut shown was
//! Ctrl+Enter, which tmux sends as a plain Enter, so writers pressed Tab
//! up to 11 times to reach Export.
#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::keybindings::Action;

fn open_dialog(h: &mut EditorTestHarness) {
    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
}

/// Tabs to the control whose row starts `label`.
fn focus(h: &mut EditorTestHarness, label: &str) {
    let focused = format!("▸ {label}");
    for _ in 0..30 {
        if h.screen_to_string().contains(&focused) {
            return;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains(&focused).unwrap();
}

#[test]
fn the_export_dialog_keeps_its_choices_and_the_name() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let path = root.join("doc.md");
    std::fs::write(&path, "# Northwind Readers\n\nQ3 report.\n").unwrap();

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

    // Save to names the file in the document's folder by its name alone,
    // and the button shows the shortcut that gets through tmux.
    open_dialog(&mut h);
    h.wait_for_screen_contains("[doc.html").unwrap();
    h.wait_for_screen_contains("[ Export ] Alt+Enter").unwrap();

    // PDF, then Cancel: the next open is on PDF still.
    focus(&mut h, "Format");
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains("[doc.pdf").unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.process_async_and_render().unwrap();
    open_dialog(&mut h);
    h.wait_for_screen_contains("(•) PDF").unwrap();

    // Back to HTML, and a name with no extension: the export gets the
    // format's, and the next open starts with that name.
    focus(&mut h, "Format");
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains("[doc.html").unwrap();
    focus(&mut h, "Save to");
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    for _ in 0.."doc.html".len() {
        h.send_key(KeyCode::Backspace, KeyModifiers::NONE).unwrap();
    }
    h.type_text("summary").unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::ALT).unwrap();
    let out = root.join("summary.html");
    h.wait_until(|_| std::fs::read_to_string(&out).is_ok_and(|s| s.contains("</html>")))
        .unwrap();
    h.wait_for_screen_contains("Exported summary.html").unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.process_async_and_render().unwrap();
    open_dialog(&mut h);
    h.wait_for_screen_contains("[summary.html").unwrap();
}
