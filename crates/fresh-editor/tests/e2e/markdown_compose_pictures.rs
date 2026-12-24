//! E2E tests for turning pictures off in composed documents: the
//! `pictures` setting of compose mode's plugin, and "Markdown: Toggle
//! Pictures" for one document.
//!
//! The document has an image on a line of its own (`red.png`, read by the
//! editor itself) and a `dot` block whose tools are two stubs: the first
//! draws a red picture, the second prints `TEXT DRAWN`. The test screen has
//! no kitty graphics, so a picture comes out as half blocks, `▀` red over
//! red, which is what `picture_rows` counts; and the block's text drawing
//! shows its picture tool was passed over (CONTRIBUTING.md Testing §2, §3).
#![cfg(unix)]

use super::typst_compose::{picture_rows, RED_PNG};
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, PluginConfig};

const DOC: &str = "# Doc\n\n![red](red.png)\n\n```dot\na -> b\n```\n\nTail.\n";

/// An executable script `name` in `dir`, running `body`.
fn script(dir: &std::path::Path, name: &str, body: &str) -> String {
    use std::os::unix::fs::PermissionsExt;
    let path = dir.join(name);
    std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// `DOC` composed, with `settings` over the stub tools' (see `composed_doc`).
fn composed(settings: serde_json::Value) -> (EditorTestHarness, tempfile::TempDir) {
    composed_doc(DOC, settings)
}

/// `doc` (beside `red.png`) composed in a trusted folder, with the `dot`
/// block's two stub tools and `settings` over them.
fn composed_doc(doc: &str, settings: serde_json::Value) -> (EditorTestHarness, tempfile::TempDir) {
    init_tracing_from_env();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let tools = temp_dir.path().join("tools");
    std::fs::create_dir(&tools).unwrap();
    let picture = script(
        &tools,
        "picture-stub",
        &format!("printf '{RED_PNG}' > \"$2\""),
    );
    let text = script(&tools, "text-stub", "echo 'TEXT DRAWN'");
    script(&root, "make-png", &format!("printf '{RED_PNG}' > red.png"));
    let made = std::process::Command::new("sh")
        .arg("make-png")
        .current_dir(&root)
        .status()
        .unwrap();
    assert!(made.success());
    let tall_png = root.join("tall.png");
    red_square(&tall_png, 200);
    let tall = script(
        &tools,
        "tall-stub",
        &format!("cp '{}' \"$2\"", tall_png.display()),
    );

    let mut all = serde_json::json!({
        "renderer_tools": {
            "tall-picture": { "command": tall, "args": ["{file}", "{out}"], "output": "png" },
            "dot-picture": { "command": picture, "args": ["{file}", "{out}"], "output": "png" },
            "dot-text": { "command": text, "args": ["{file}"] },
        },
        "renderer_languages": {
            "dot": { "tools": ["dot-picture", "dot-text"] },
            "tall": { "tools": ["tall-picture"] },
        },
    });
    for (k, v) in settings.as_object().unwrap() {
        all[k] = v.clone();
    }
    let mut config = Config::default();
    config.plugins.insert(
        "markdown_compose".to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings: all,
        },
    );
    let mut h = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry()
            .with_config(config),
    )
    .unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(fresh::input::keybindings::Action::WorkspaceTrustTrust);
    let path = root.join("doc.md");
    std::fs::write(&path, doc).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    run(&mut h, "Markdown: Rendered View");
    (h, temp_dir)
}

fn run(h: &mut EditorTestHarness, command: &str) {
    h.run_palette_command(command).unwrap();
    h.wait_for_prompt_closed().unwrap();
}

fn screen_has(h: &EditorTestHarness, text: &str) -> bool {
    h.screen_to_string().contains(text)
}

/// Both the image and the block drawn as pictures: neither named, and the
/// block neither drawn as text nor left as code.
fn pictures_drawn(h: &EditorTestHarness) -> bool {
    picture_rows(h) > 0
        && !screen_has(h, "Image: red")
        && !screen_has(h, "TEXT DRAWN")
        && !screen_has(h, "a -> b")
}

/// No picture: the image's line names it, the block is drawn as text.
fn no_pictures(h: &EditorTestHarness) -> bool {
    picture_rows(h) == 0 && screen_has(h, "Image: red") && screen_has(h, "TEXT DRAWN")
}

/// "Markdown: Toggle Pictures" turns a document's pictures off, the image
/// named and the block drawn by its text tool, and on again.
#[test]
fn pictures_can_be_turned_off_and_on_in_a_document() {
    let (mut h, _tmp) = composed(serde_json::json!({}));
    h.wait_until(pictures_drawn).unwrap();

    run(&mut h, "Markdown: Toggle Pictures");
    h.wait_until(|h| no_pictures(h) && h.get_status_bar().contains("Pictures off"))
        .unwrap();

    run(&mut h, "Markdown: Toggle Pictures");
    h.wait_until(|h| pictures_drawn(h) && h.get_status_bar().contains("Pictures on"))
        .unwrap();
}

/// The `pictures` setting: "never" draws none, and "pixels" none where the
/// terminal draws half blocks, as the test screen does. The toggle then
/// says the setting keeps them off.
#[test]
fn the_setting_keeps_pictures_off() {
    for setting in ["never", "pixels"] {
        let (mut h, _tmp) = composed(serde_json::json!({ "pictures": setting }));
        h.wait_until(no_pictures).unwrap();
        run(&mut h, "Markdown: Toggle Pictures");
        // "Pictures are off in Settings…", cut short on the status bar.
        h.wait_until(|h| h.get_status_bar().contains("Pictures are of"))
            .unwrap();
        assert!(no_pictures(&h), "{setting}: {}", h.screen_to_string());
    }
}

/// The setting changed while a document is composed (as saving Settings
/// does): its pictures go at once under "never", and come back under
/// "always".
#[test]
fn changing_the_setting_redraws_open_documents() {
    let (mut h, _tmp) = composed(serde_json::json!({}));
    h.wait_until(pictures_drawn).unwrap();

    for (setting, drawn) in [("never", false), ("always", true)] {
        let mut config = h.editor().config_for_tests().clone();
        config.plugins.get_mut("markdown_compose").unwrap().settings["pictures"] =
            serde_json::json!(setting);
        h.editor_mut().set_config(config);
        h.editor_mut().fire_config_changed_hook();
        if drawn {
            h.wait_until(pictures_drawn).unwrap();
        } else {
            h.wait_until(no_pictures).unwrap();
        }
    }
}

/// A picture block that ends the document is drawn, with a final newline or
/// without, as tall as with text after it.
#[test]
fn a_picture_block_that_ends_the_document_is_drawn() {
    let block = "```dot\na -> b\n```";
    let drawn = |h: &EditorTestHarness| picture_rows(h) > 0 && !screen_has(h, "a -> b");
    let tall = |doc: &str| {
        let (mut h, _tmp) = composed_doc(doc, serde_json::json!({}));
        h.wait_until(drawn).unwrap();
        picture_rows(&h)
    };
    let followed = tall(&format!("# Doc\n\ntext\n\n{block}\n\nTail.\n"));
    assert_eq!(tall(&format!("# Doc\n\ntext\n\n{block}")), followed);
    assert_eq!(tall(&format!("# Doc\n\ntext\n\n{block}\n")), followed);
}

/// The last block of a document longer than the screen is drawn once
/// scrolled to, and moving into it shows its source, the picture under it.
#[test]
fn the_last_picture_block_of_a_long_document_is_reached() {
    let lines: String = (0..40).map(|n| format!("line {n}\n\n")).collect();
    let doc = format!("{lines}```dot\na -> b\n```\n");
    let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| picture_rows(h) > 0 && !screen_has(h, "a -> b"))
        .unwrap();
    h.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| picture_rows(h) > 0 && screen_has(h, "a -> b"))
        .unwrap();
}

/// A picture block that starts the document is drawn while the cursor is
/// past it, with text after it or nothing.
#[test]
fn a_picture_block_that_starts_the_document_is_drawn() {
    for tail in ["", "Tail.\n", "\nTail.\n"] {
        let doc = format!("```dot\na -> b\n```\n{tail}");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
        h.wait_until(|h| picture_rows(h) > 0 && !screen_has(h, "a -> b"))
            .unwrap();
        assert_eq!(screen_has(&h, "Tail."), !tail.is_empty());
    }
}

/// A block drawn as text that ends the document has its whole frame.
#[test]
fn a_text_drawing_that_ends_the_document_is_drawn() {
    for end in ["", "\n"] {
        let doc = format!("# Doc\n\n```dot\na -> b\n```{end}");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({ "pictures": "never" }));
        h.wait_until(|h| screen_has(h, "TEXT DRAWN") && screen_has(h, "└──"))
            .unwrap();
        assert!(!screen_has(&h, "a -> b"), "{}", h.screen_to_string());
    }
}

/// An HTML image alone in its block, bare or in simple wrappers on lines of
/// their own or not, is drawn as `![](…)` is, with none of its markup shown.
#[test]
fn an_html_image_is_drawn_as_a_markdown_one() {
    let html = [
        "<img src=\"./red.png\" alt=\"bare\" />",
        "<div class=\"x\">\n  <img src=\"./red.png\" alt=\"A > pic\" />\n</div>",
        "<p align=\"center\"><a href=\"https://x.test/\"><img src='red.png'></a></p>",
        "<figure>\n<picture>\n<source srcset=\"a.png\">\n<img\n  src=\"red.png\"\n>\n</picture>\n</figure>",
        "<CENTER>\n<IMG SRC=red.png>\n</CENTER>",
    ];
    let shown = |image: &str| {
        let (mut h, _tmp) = composed_doc(
            &format!("Before.\n\n{image}\n\nAfter.\n"),
            serde_json::json!({}),
        );
        h.wait_until(|h| picture_rows(h) > 0).unwrap();
        // The document's own rows, without the tab and the panes beside it.
        let screen = h.screen_to_string();
        let from = screen.find("Before.").unwrap();
        screen[from..screen.find("After.").unwrap()].to_string()
    };
    let markdown = shown("![red](red.png)");
    for image in html {
        assert_eq!(shown(image), markdown, "{image}");
    }
}

/// The source of an HTML image shows while the cursor is on any of its
/// lines, over the picture, which is alone again once it leaves.
#[test]
fn an_html_image_shows_its_source_under_the_cursor() {
    let doc = "Before.\n\n<div>\n<img src=\"red.png\">\n</div>\n\nAfter.\n";
    let (mut h, _tmp) = composed_doc(doc, serde_json::json!({}));
    let drawn = |h: &EditorTestHarness| picture_rows(h) > 0 && !screen_has(h, "<div>");
    let source = |h: &EditorTestHarness| {
        picture_rows(h) > 0
            && ["<div>", "<img src=\"red.png\">", "</div>"]
                .iter()
                .all(|t| screen_has(h, t))
    };
    h.wait_until(drawn).unwrap();
    for _ in 0..2 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    for _ in 0..3 {
        h.wait_until(source).unwrap();
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.wait_until(drawn).unwrap();
}

/// An HTML image that can't be drawn (no such file, a web address, pictures
/// off) is named, as a Markdown one is.
#[test]
fn an_html_image_that_is_not_drawn_is_named() {
    let doc = "Before.\n\n<div>\n  <img src=\"red.png\" alt=\"here\">\n</div>\n\n\
        <img src=\"gone.png\" alt=\"gone\">\n\n\
        <img src=\"https://x.test/a.png\" alt=\"far &amp; away\">\n\nAfter.\n";
    let named = |h: &EditorTestHarness| {
        screen_has(h, "Image: gone — gone.png")
            && screen_has(h, "Image: far & away — https://x.test/a.png")
            && !screen_has(h, "<")
    };
    let (mut h, _tmp) = composed_doc(doc, serde_json::json!({}));
    h.wait_until(|h| picture_rows(h) > 0 && named(h)).unwrap();
    assert!(!screen_has(&h, "Image: here"), "{}", h.screen_to_string());

    let (mut h, _tmp) = composed_doc(doc, serde_json::json!({ "pictures": "never" }));
    h.wait_until(|h| screen_has(h, "Image: here — red.png") && named(h))
        .unwrap();
    assert_eq!(picture_rows(&h), 0);
}

/// `width` and `height` make an HTML image smaller, in pixels or a share of
/// the text's width, and never larger than it is.
#[test]
fn an_html_image_is_drawn_at_its_width_and_height() {
    let rows = |attrs: &str| {
        let doc = format!("Before.\n\n<img src=\"red.png\" {attrs}>\n\nAfter.\n");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.wait_until(|h| picture_rows(h) > 0).unwrap();
        picture_rows(&h)
    };
    // `red.png` is 40 pixels square: 2 rows of the test screen's 10×20 cells.
    assert_eq!(rows(""), 2);
    assert_eq!(rows("width=\"20\""), 1);
    assert_eq!(rows("height=\"20px\""), 1);
    assert_eq!(rows("width=\"100%\""), 2);
    assert_eq!(rows("width=\"400\" height=\"400\""), 2);
}

/// Other HTML stays as written: an image with text beside it, one in a tag
/// that is not a simple wrapper, a wrapper that isn't closed, code.
#[test]
fn other_html_is_left_as_written() {
    let doc = "Before.\n\n<div>\n<img src=\"red.png\">\ncaption\n</div>\n\n\
        <table><tr><td><img src=\"red.png\"></td></tr></table>\n\n\
        <p><img src=\"red.png\" alt=\"open\">\n\n\
        ```html\n<img src=\"red.png\" alt=\"code\">\n```\n\n![last](red.png)\n";
    let (mut h, _tmp) = composed_doc(doc, serde_json::json!({}));
    // The Markdown image after them is drawn, alone.
    h.wait_until(|h| picture_rows(h) > 0).unwrap();
    assert_eq!(picture_rows(&h), 2);
    for source in [
        "caption",
        "<td><img src=\"red.png\"></td>",
        "<p><img src=\"red.png\" alt=\"open\">",
        "<img src=\"red.png\" alt=\"code\">",
    ] {
        assert!(screen_has(&h, source), "{source}\n{}", h.screen_to_string());
    }
}

/// A red square of `side` pixels, as a PNG file at `path`.
fn red_square(path: &std::path::Path, side: u32) {
    let file = std::fs::File::create(path).unwrap();
    let mut encoder = png::Encoder::new(file, side, side);
    encoder.set_color(png::ColorType::Rgb);
    let mut writer = encoder.write_header().unwrap();
    let pixels = [255, 0, 0].repeat((side * side) as usize);
    writer.write_image_data(&pixels).unwrap();
}

/// The pictures a document can show: an image line, a line of HTML, HTML on
/// several lines, a drawn block; each ten rows tall.
const TALL: [&str; 4] = [
    "![red](tall.png)",
    "<img src=\"tall.png\">",
    "<div>\n<img src=\"tall.png\">\n</div>",
    "```tall\na -> b\n```",
];

/// A picture scrolled part way past the pane's top shows the rest of itself,
/// also when lines hidden before its own are what the pane starts with.
#[test]
fn a_picture_scrolled_past_the_top_shows_its_rest() {
    for image in TALL {
        let tail: String = (0..60).map(|n| format!("line {n}\n\n")).collect();
        let doc = format!("# Doc\n\nBefore.\n\n{image}\n\n{tail}");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.wait_until(|h| picture_rows(h) == 10).unwrap();
        // Three rows a step; the picture starts four rows down.
        for left in [10, 8, 5, 2, 0] {
            h.mouse_scroll_down(40, 10).unwrap();
            h.wait_until(|h| picture_rows(h) == left).unwrap();
        }
    }
}

/// The same with the cursor in a block, whose source lines shown above its
/// picture are scrolled past too.
#[test]
fn a_picture_under_its_shown_source_scrolls_past_the_top() {
    let tail: String = (0..60).map(|n| format!("line {n}\n\n")).collect();
    for (block, source) in [(TALL[2], "<div>"), (TALL[3], "a -> b")] {
        let doc = format!("{block}\n\n{tail}");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        // The cursor is on the first line: three lines, then the picture.
        h.wait_until(|h| picture_rows(h) == 10 && screen_has(h, source))
            .unwrap();
        for left in [10, 7, 4] {
            h.mouse_scroll_down(40, 10).unwrap();
            h.wait_until(|h| picture_rows(h) == left).unwrap();
        }
    }
}

/// The picture is there while the cursor is on the line right after it.
#[test]
fn a_picture_stays_with_the_cursor_on_the_line_after_it() {
    for image in TALL {
        let doc = format!("Before.\n\n{image}\n\nAfter.\n");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.wait_until(|h| picture_rows(h) == 10).unwrap();
        // Down through the image's lines, onto the blank one after them.
        for _ in 0..image.lines().count() + 2 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
            h.process_async_and_render().unwrap();
        }
        h.wait_until(|h| picture_rows(h) == 10).unwrap();
        assert!(!screen_has(&h, "tall"), "{}", h.screen_to_string());
        // The cursor's row is below the picture's.
        let (_, cursor) = h.screen_cursor_position();
        let screen = h.screen_to_string();
        let after = screen.lines().position(|l| l.contains("After."));
        assert_eq!(after, Some(usize::from(cursor) + 1), "{image}");
    }
}

/// A picture below the pane is not painted over a paragraph that runs into
/// the pane's end, wrapped at the page's width.
#[test]
fn a_picture_below_the_pane_leaves_the_text_at_its_end() {
    let lines: String = (0..40).map(|n| format!("line {n}\n\n")).collect();
    let paragraph = "word ".repeat(300);
    let doc = format!("{lines}{paragraph}\n\n{}\n", TALL[2]);
    let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
    // Seen at the document's end, so it is drawn and placed.
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| picture_rows(h) == 10).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| screen_has(h, "line 0")).unwrap();
    // Down until the paragraph is in view whole, the picture under it.
    while !(picture_rows(&h) > 0 && !screen_has(&h, "line ")) {
        h.mouse_scroll_down(40, 10).unwrap();
        let screen = h.screen_to_string();
        let covered = screen
            .lines()
            .any(|l| l.contains('▀') && l.contains("word"));
        assert!(!covered, "{screen}");
    }
}

/// Blocks hidden whole, one right after the other: each picture on rows of
/// its own, whichever is taller, and also once scrolled past the first.
#[test]
fn pictures_of_blocks_in_a_row_are_all_drawn() {
    let short = "<div>\n<img src=\"tall.png\" height=\"40\">\n</div>";
    let tail: String = (0..60).map(|n| format!("line {n}\n\n")).collect();
    for (blocks, rows) in [
        ([TALL[2], short], 12),
        ([short, TALL[2]], 12),
        ([TALL[3], TALL[2]], 20),
    ] {
        let doc = format!("Before.\n\n{}\n\n{tail}", blocks.join("\n"));
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.wait_until(|h| picture_rows(h) == rows).unwrap();
        // Scrolled, they fill the pane from its top to the blank line above
        // the text: below the menu and the tabs.
        for _ in 0..3 {
            h.mouse_scroll_down(40, 10).unwrap();
            h.wait_until(|h| {
                let screen = h.screen_to_string();
                let text = screen.lines().position(|l| l.contains("line 0 "));
                text.is_some_and(|text| picture_rows(h) == text - 3)
            })
            .unwrap();
        }
    }
}

/// A drawn block whose source is much longer than the pane: its picture shows
/// whether it ends the document or not, and so does the text after it.
#[test]
fn a_picture_block_with_a_long_source_is_drawn() {
    let source = "a -> b\n".repeat(150);
    for after in ["", "\nAfter.\n"] {
        let doc = format!("Before.\n\n```tall\n{source}```\n{after}");
        let (mut h, _tmp) = composed_doc(&doc, serde_json::json!({}));
        h.wait_until(|h| picture_rows(h) == 10 && screen_has(h, after.trim()))
            .unwrap();
    }
}

/// An image that HTML doesn't show, or that is part of a paragraph, stays as
/// written.
#[test]
fn an_image_in_a_comment_or_a_paragraph_is_not_drawn() {
    let doc = "<!--\n\n<img src=\"red.png\" alt=\"one\">\n\n-->\n\n\
               <pre>\n\n<img src=\"red.png\" alt=\"two\">\n\n</pre>\n\n\
               Text\n<img src=\"red.png\" alt=\"three\">\n\n\
               <img src=\"red.png\" width=\"100\" alt=\"four\">\n\nAfter.\n";
    let (mut h, _tmp) = composed_doc(doc, serde_json::json!({}));
    h.wait_until(|h| picture_rows(h) > 0 && !screen_has(h, "four"))
        .unwrap();
    for alt in ["one", "two", "three"] {
        assert!(screen_has(&h, alt), "{alt}: {}", h.screen_to_string());
    }
}
