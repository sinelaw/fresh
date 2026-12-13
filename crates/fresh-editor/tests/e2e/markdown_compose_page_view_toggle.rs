//! E2E: turning page view on lays the text out at once, without an edit.
//!
//! Page view turns the editor's own line wrap off and leaves the wrapping to
//! the `markdown_compose` plugin, which decorates the lines `lines_changed`
//! offers it. The lines on screen had already been offered (and marked seen)
//! in source mode, so after the toggle none were offered again: a long line
//! ran off the page measure, cut off, until an edit or a scroll produced a
//! batch. The toggle now asks for the visible lines again.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;

const FIRST: &str = "Opening";
const LAST: &str = "Closingword";

#[test]
fn page_view_wraps_without_an_edit() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project");
    std::fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);

    // One paragraph on one source line, far wider than the page measure (80).
    let words = "plain words that run on and on ".repeat(8);
    let content = format!("{FIRST} {words}{LAST}\n");
    let path = project_root.join("notes.md");
    std::fs::write(&path, &content).unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(140, 30, Config::default(), project_root)
            .unwrap();
    harness.open_file(&path).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains(FIRST);

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Toggle Page View").unwrap();
    harness
        .wait_for_screen_contains("Toggle Page View")
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Wrapped at the measure: the paragraph's first row ends within the page
    // (its margin plus 80 columns, well short of the 140-column pane), and its
    // last word is on screen. Cut off, the first row runs to the pane's edge
    // and the last word is past it.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            let Some(first_row) = screen.lines().find(|l| l.contains(FIRST)) else {
                return false;
            };
            // The scrollbar's thumb may sit at the row's end; the text is ASCII.
            let text = first_row.trim_end_matches(|c: char| c.is_whitespace() || !c.is_ascii());
            text.chars().count() <= 115 && screen.contains(LAST)
        })
        .unwrap();
}
