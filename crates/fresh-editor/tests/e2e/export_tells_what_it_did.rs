//! E2E: the Export dialog says when it replaces a file or makes a folder,
//! and the export ends with a notice that says where the file went.
//!
//! In the study, a writer's good PDF was replaced by a worse one without a
//! word, a folder was made without one, and the only report was a status
//! line cut off before the file's name.
#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::keybindings::Action;

/// Tabs through the dialog to the button `label`, and presses it.
fn press(h: &mut EditorTestHarness, label: &str) {
    let focused = format!("▸ [ {label} ]");
    for _ in 0..30 {
        if h.screen_to_string().contains(&focused) {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains(&focused).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
}

#[test]
fn export_says_what_it_replaced_and_made() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let path = root.join("doc.md");
    std::fs::write(&path, "# Northwind Readers\n\nQ3 report.\n").unwrap();
    // An earlier export, which this one replaces.
    let out = root.join("doc.html");
    std::fs::write(&out, "an earlier export").unwrap();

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
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    // Before it is pressed, the dialog says the file is there, and its
    // button what pressing it does.
    h.wait_for_screen_contains("doc.html is there already.")
        .unwrap();
    press(&mut h, "Replace");
    h.wait_until(|_| std::fs::read_to_string(&out).is_ok_and(|s| s.contains("</html>")))
        .unwrap();
    // The notice names the file and its folder in full, and what it did.
    h.wait_for_screen_contains("Exported doc.html").unwrap();
    h.wait_for_screen_contains("It replaced the file that was there.")
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("Show folder") && screen.contains("Open"),
        "the notice opens the file or its folder:\n{screen}"
    );

    // Into a folder that isn't there: the dialog says it makes it.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.process_async_and_render().unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    for _ in 0..30 {
        if h.screen_to_string().contains("▸ Save to") {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains("▸ Save to").unwrap();
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    for _ in 0.."doc.html".len() {
        h.send_key(KeyCode::Backspace, KeyModifiers::NONE).unwrap();
    }
    h.type_text("drafts/doc.html").unwrap();
    h.wait_for_screen_contains("There is no folder").unwrap();
    press(&mut h, "Export");
    let made = root.join("drafts").join("doc.html");
    h.wait_until(|_| std::fs::read_to_string(&made).is_ok_and(|s| s.contains("</html>")))
        .unwrap();
    h.wait_for_screen_contains("The folder was made for it.")
        .unwrap();
}
