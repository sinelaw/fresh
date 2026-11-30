//! Scrolling a composed Markdown document a row at a time (`scroll_down` /
//! `scroll_up`, Ctrl+Down / Ctrl+Up) moves the view exactly one row each time.
//!
//! Compose view hides markup — `**`, a link's brackets and parentheses —
//! and draws a link as its text and URL, so a line takes a different number
//! of rows on screen than its source would. The keyboard's scroll used to
//! count a line's rows from the source, so where the two differ a step
//! either left the view where it was or moved it back a row before the next
//! step moved it on: a hitch, every few lines, in a smooth scroll.

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

/// The rows of text in the pane, without the scrollbar column.
fn body(h: &EditorTestHarness) -> Vec<String> {
    h.screen_to_string()
        .lines()
        .skip(2)
        .take(20)
        .map(|l| {
            l.chars()
                .take(70)
                .collect::<String>()
                .trim_end()
                .to_string()
        })
        .collect()
}

#[test]
fn ctrl_down_and_up_scroll_a_composed_document_one_row_at_a_time() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins = root.join("plugins");
    std::fs::create_dir(&plugins).unwrap();
    copy_plugin(&plugins, "markdown_compose");
    copy_plugin_lib(&plugins);
    let mut text = String::from("# Title\n\n");
    for n in 0..12 {
        text.push_str(&format!(
            "Paragraph {n} is **long enough** to wrap: it has [a link](https://example.com/{n}/path) \
             and more words after the link, so that compose draws it on more rows than one.\n\n\
             [Site {n}](https://example.com/{n}) &nbsp;·&nbsp;\n[Docs {n}](https://example.com/docs/{n})\n\n"
        ));
    }
    let md = root.join("doc.md");
    std::fs::write(&md, text).unwrap();
    let mut h = EditorTestHarness::create(
        72,
        24,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry(),
    )
    .unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Paragraph 0 is long enough"))
        .unwrap();

    for step in 1..=60 {
        let before = body(&h);
        h.send_key(KeyCode::Down, KeyModifiers::CONTROL).unwrap();
        // What the pane showed, moved up one row. Waited for rather than
        // read off the next frame: compose decorates newly shown lines a
        // frame or so later. A step that moved the view any other way never
        // gets there, and the wait reports the screen it was left on.
        h.wait_until(|h| {
            let after = body(h);
            after[..after.len() - 1] == before[1..]
        })
        .unwrap_or_else(|e| panic!("step {step}: the view did not move up one row: {e}"));
    }
    // And back, a row at a time (Ctrl+Up).
    for step in 1..=60 {
        let before = body(&h);
        h.send_key(KeyCode::Up, KeyModifiers::CONTROL).unwrap();
        h.wait_until(|h| {
            let after = body(h);
            after[1..] == before[..before.len() - 1]
        })
        .unwrap_or_else(|e| panic!("step {step} up: the view did not move down one row: {e}"));
    }
}
