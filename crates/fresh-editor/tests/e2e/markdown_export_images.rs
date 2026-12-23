//! E2E: the images a document places with raw HTML (`<img>`) are in its
//! export: in the dialog's preview, in the PDF, and inside the HTML page.
//!
//! The document's only picture is `red.png`, so red half blocks on the
//! screen are the preview showing it.
#![cfg(all(unix, feature = "pdf-export"))]

use super::typst_compose::{picture_rows, RED_PNG};
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::keybindings::Action;
use std::path::PathBuf;

/// Wide enough that cells of the preview are all red.
const WRAPPED: &str =
    "<div class=\"x\">\n  <img src=\"./red.png\" alt=\"A pic\" width=\"400\" />\n</div>\n";

/// The Export dialog open on `doc`, which is beside `red.png`; and the
/// document's folder.
fn exporting(doc: &str) -> (EditorTestHarness, tempfile::TempDir, PathBuf) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    let plugins_dir = root.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let made = std::process::Command::new("sh")
        .args(["-c", &format!("printf '{RED_PNG}' > red.png")])
        .current_dir(&root)
        .status()
        .unwrap();
    assert!(made.success());
    let path = root.join("doc.md");
    std::fs::write(&path, doc).unwrap();
    let mut h = EditorTestHarness::create(
        140,
        44,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_for_screen_contains("Export doc.md").unwrap();
    (h, temp_dir, root)
}

/// Tabs through the dialog to the control `label`.
fn tab_to(h: &mut EditorTestHarness, label: &str) {
    let focused = format!("▸ {label}");
    for _ in 0..30 {
        if h.screen_to_string().contains(&focused) {
            break;
        }
        h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        h.process_async_and_render().unwrap();
    }
    h.wait_for_screen_contains(&focused).unwrap();
}

/// The exported `name`, once it is written whole (it ends in `end`).
fn exported(h: &mut EditorTestHarness, root: &std::path::Path, name: &str, end: &str) -> String {
    h.send_key(KeyCode::Enter, KeyModifiers::ALT).unwrap();
    let out = root.join(name);
    let read = || String::from_utf8_lossy(&std::fs::read(&out).unwrap_or_default()).into_owned();
    h.wait_until(|_| read().trim_end().ends_with(end)).unwrap();
    read()
}

/// An image in a wrapper, one alone, and one in a line of text are each in
/// the preview.
#[test]
fn the_preview_shows_html_images() {
    for image in [
        WRAPPED,
        "<img src=\"./red.png\" alt=\"bare\" width=\"400\" />\n",
        "Some text <img src=\"red.png\" alt=\"in a line\" width=\"400\"> and more.\n",
    ] {
        let (mut h, _tmp, _root) = exporting(&format!("# Doc\n\n{image}"));
        h.wait_until(|h| picture_rows(h) > 0).unwrap();
    }
}

#[test]
fn a_pdf_has_html_images() {
    let (mut h, _tmp, root) = exporting(&format!("# Doc\n\n{WRAPPED}"));
    tab_to(&mut h, "Format");
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains("[doc.pdf").unwrap();
    let pdf = exported(&mut h, &root, "doc.pdf", "%%EOF");
    assert!(pdf.contains("/Image"), "the PDF holds the picture");
}

/// With **Put images in the file**, an HTML page has its HTML images inside
/// it, as its Markdown ones; without, both are links as written.
#[test]
fn a_page_has_html_images_inside_it() {
    let doc = format!("# Doc\n\n{WRAPPED}\ntext <img src=\"red.png\">\n\n![md](red.png)\n");
    let (mut h, _tmp, root) = exporting(&doc);
    let page = exported(&mut h, &root, "doc.html", "</html>");
    assert_eq!(page.matches("src=\"data:image/png;base64,").count(), 3);
    assert!(!page.contains("red.png"), "no link to the file is left");
    assert!(
        page.contains("alt=\"A pic\""),
        "the rest of the tag is kept"
    );

    let (mut h, _tmp, root) = exporting(&doc);
    tab_to(&mut h, "[v] Put images in the file");
    h.send_key(KeyCode::Char(' '), KeyModifiers::NONE).unwrap();
    let page = exported(&mut h, &root, "doc.html", "</html>");
    assert!(!page.contains("data:image/png"));
    assert!(page.contains("<img src=\"./red.png\" alt=\"A pic\" width=\"400\" />"));
}
