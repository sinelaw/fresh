//! E2E: the Export dialog says when it replaces a file or makes a folder,
//! and opens the file or its folder when asked.
//!
//! In the study, a writer's good PDF was replaced by a worse one without a
//! word, a folder was made without one, and the only report was a status
//! line cut off before the file's name.
#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::keybindings::Action;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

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

    // Into a folder that isn't there: the dialog says it makes it.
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
}

/// Tabs through the dialog to the toggle shown as `shown` (`[ ] label` or
/// `[v] label`), and flips it.
fn flip(h: &mut EditorTestHarness, shown: &str) {
    let focused = format!("▸ {shown}");
    for _ in 0..30 {
        if h.screen_to_string().contains(&focused) {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains(&focused).unwrap();
    h.send_key(KeyCode::Char(' '), KeyModifiers::NONE).unwrap();
    let flipped = if let Some(label) = shown.strip_prefix("[ ] ") {
        format!("[v] {label}")
    } else {
        format!("[ ] {}", shown.trim_start_matches("[v] "))
    };
    h.wait_for_screen_contains(&flipped).unwrap();
}

/// **Open the folder when done** opens the folder the export went to, and
/// **Open the file when done** the file: each only what it says.
#[test]
fn export_opens_its_file_or_folder_when_asked() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let path = root.join("doc.md");
    std::fs::write(&path, "# Northwind Readers\n\nQ3 report.\n").unwrap();

    let mut h = EditorTestHarness::create(
        140,
        44,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    let opened: Arc<Mutex<Vec<PathBuf>>> = Arc::default();
    let seen = Arc::clone(&opened);
    h.editor_mut()
        .set_system_opener(Arc::new(move |p: &Path| -> Result<(), String> {
            seen.lock().unwrap().push(p.to_path_buf());
            Ok(())
        }));
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("Northwind").unwrap();
    let canonical = |p: &Path| p.canonicalize().ok();
    let folder = canonical(&root);
    let out = root.join("doc.html");

    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    flip(&mut h, "[ ] Open the folder when done");
    h.send_key(KeyCode::Enter, KeyModifiers::ALT).unwrap();
    h.wait_until(|_| !opened.lock().unwrap().is_empty())
        .unwrap();
    {
        let opened = opened.lock().unwrap();
        assert_eq!(opened.len(), 1, "only the folder is opened: {opened:?}");
        assert_eq!(
            canonical(&opened[0]),
            folder,
            "the export's folder is opened: {opened:?}"
        );
    }
    h.wait_until(|_| std::fs::read_to_string(&out).is_ok_and(|s| s.contains("</html>")))
        .unwrap();

    // The file, and not its folder: the dialog kept the folder's box ticked.
    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    flip(&mut h, "[v] Open the folder when done");
    flip(&mut h, "[ ] Open the file when done");
    h.send_key(KeyCode::Enter, KeyModifiers::ALT).unwrap();
    h.wait_until(|_| opened.lock().unwrap().len() > 1).unwrap();
    let opened = opened.lock().unwrap().clone();
    assert_eq!(opened.len(), 2, "only the file is opened: {opened:?}");
    assert_eq!(
        canonical(&opened[1]),
        canonical(&out),
        "the export is opened: {opened:?}"
    );
}

/// The preview's heading counts the pages. In the study, a writer had to
/// check in a PDF viewer whether the flyer fitted on one page.
#[test]
fn export_counts_the_pages() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let path = root.join("flyer.md");
    let long: String = (0..12)
        .map(|k| format!("## Part {k}\n\n{}\n\n", "Words to fill a page. ".repeat(40)))
        .collect();
    std::fs::write(&path, format!("# Winter Sale\n\n{long}")).unwrap();

    let mut h = EditorTestHarness::create(
        140,
        44,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("Winter Sale").unwrap();

    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export flyer.md").unwrap();
    // A web page has no pages; a PDF's are counted.
    h.wait_for_screen_contains("[flyer.html").unwrap();
    h.wait_for_screen_contains("Preview ").unwrap();
    assert!(!h.screen_to_string().contains("Preview: page"));
    for _ in 0..30 {
        if h.screen_to_string().contains("▸ Format") {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains("[flyer.pdf").unwrap();
    h.wait_for_screen_contains("Preview: page 1 of").unwrap();
    let screen = h.screen_to_string();
    let count = screen
        .split("Preview: page 1 of ")
        .nth(1)
        .and_then(|s| s.split(|c: char| !c.is_ascii_digit()).next())
        .and_then(|n| n.parse::<usize>().ok())
        .unwrap_or_else(|| panic!("the preview's heading counts the pages:\n{screen}"));
    assert!(count > 1, "a long document has more than a page:\n{screen}");

    // A smaller size typed, and Alt+Enter at once: the PDF is set at the
    // size the field shows, though the field was never left.
    for _ in 0..30 {
        if h.screen_to_string().contains("▸ Size") {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.type_text("6").unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::ALT).unwrap();
    let out = root.join("flyer.pdf");
    h.wait_until(|_| std::fs::read(&out).is_ok_and(|b| b.trim_ascii_end().ends_with(b"%%EOF")))
        .unwrap();
    // Its pages: a page object each (the tree of them is `/Pages`).
    let pdf = std::fs::read(&out).unwrap();
    let occurs = |needle: &[u8]| pdf.windows(needle.len()).filter(|w| *w == needle).count();
    let pages = occurs(b"/Type /Page") - occurs(b"/Type /Pages");
    assert!(pages >= 1, "the PDF's pages are counted");
    assert!(
        pages < count,
        "set at 6, the {count} pages at 16 are fewer, not {pages}"
    );
}
