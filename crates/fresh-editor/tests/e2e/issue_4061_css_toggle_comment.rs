//! Issue #4061: neither Ctrl+/ nor the Toggle Comment command did anything
//! on a CSS file, because CSS has no line comment to put a line behind --
//! only the `/* */` pair -- and the command stopped as soon as it found no
//! line-comment prefix.
//!
//! These drive the real keys and the real command and read the lines back
//! off the screen.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use tempfile::TempDir;

/// A harness with `name` open, holding `text`.
fn open(name: &str, text: &str) -> (TempDir, EditorTestHarness) {
    let dir = TempDir::new().unwrap();
    let path = dir.path().join(name);
    std::fs::write(&path, text).unwrap();
    let mut harness =
        EditorTestHarness::create(80, 24, HarnessOptions::new().with_config(Config::default()))
            .unwrap();
    harness.open_file(&path).unwrap();
    harness.render().unwrap();
    (dir, harness)
}

/// The buffer's first `count` lines as the screen shows them, without the
/// gutter, the marks a selection draws or the blanks at the end.
fn text_rows(harness: &EditorTestHarness, count: u16) -> Vec<String> {
    (0..count)
        .map(|line| {
            // Past the column that marks a folded or selected line, then
            // past the line number and its separator.
            let row: String = harness.screen_row_text(line + 2).chars().skip(1).collect();
            let text = row.split_once('│').map_or(row.as_str(), |(_, t)| t);
            // A selected space is drawn as a dot, and the row's right edge
            // carries the selection's own mark.
            text.strip_prefix(' ')
                .unwrap_or(text)
                .replace('·', " ")
                .trim_end()
                .trim_end_matches('▌')
                .trim_end()
                .to_string()
        })
        .collect()
}

#[test]
fn ctrl_slash_wraps_a_css_line_in_a_block_comment() {
    let (_dir, mut harness) = open("style.css", ".foo {\n    color: red;\n}\n");
    assert_eq!(
        text_rows(&harness, 3),
        [".foo {", "    color: red;", "}"],
        "the file as opened"
    );

    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        text_rows(&harness, 3),
        ["/* .foo { */", "    color: red;", "}"],
        "Ctrl+/ on a CSS line wraps it in /* */"
    );
}

#[test]
fn ctrl_slash_twice_leaves_the_css_lines_as_they_were() {
    let (_dir, mut harness) = open("style.css", ".foo {\n    color: red;\n}\n");

    // Every line of the file, then Ctrl+/ twice.
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(
        text_rows(&harness, 3),
        ["/* .foo { */", "    /* color: red; */", "/* } */"],
        "each line is wrapped at its own indentation"
    );

    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(
        text_rows(&harness, 3),
        [".foo {", "    color: red;", "}"],
        "and the second toggle puts them back"
    );
}

#[test]
fn the_toggle_comment_command_comments_a_css_line() {
    let (_dir, mut harness) = open("style.css", ".foo {\n    color: red;\n}\n");

    // The command from the palette, as the issue reports it.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Toggle Comment").unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        text_rows(&harness, 1),
        ["/* .foo { */"],
        "the Toggle Comment command comments a CSS line"
    );
}

#[test]
fn ctrl_slash_wraps_an_html_line_in_its_own_block_comment() {
    let (_dir, mut harness) = open("page.html", "<div>\n  <p>hi</p>\n</div>\n");

    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        text_rows(&harness, 1),
        ["<!-- <div> -->"],
        "HTML uses its own pair, not CSS's"
    );
}

#[test]
fn ctrl_slash_still_uses_the_line_comment_where_there_is_one() {
    let (_dir, mut harness) = open("main.rs", "fn main() {\n}\n");

    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        text_rows(&harness, 1),
        ["// fn main() {"],
        "a language with a line comment is unchanged by the fallback"
    );
}
