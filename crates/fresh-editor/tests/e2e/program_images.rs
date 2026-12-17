//! E2E tests for pictures a program draws, shown in a buffer: Markdown
//! compose's `image` renderer (an image on a line of its own) and the image
//! viewer (an image file opens as its picture).
//!
//! Both run a program that draws with the kitty graphics protocol — by
//! default `kitten icat` — in a terminal no pane shows, and draw what it
//! sent. A stub script stands in for it, so the picture is known exactly: a
//! 2×2 px red image over 4×2 cells. The test screen has no kitty graphics,
//! so the picture comes out as half blocks, `▀` in red over red, which is
//! what these tests look for (CONTRIBUTING.md Testing §2, §3).
#![cfg(unix)]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, PluginConfig};

/// A program that draws the red picture, whatever it is asked to draw, and
/// leaves a `ran` file beside itself, so a test can tell it was run.
fn stub_drawer(dir: &std::path::Path) -> String {
    use std::os::unix::fs::PermissionsExt;
    let path = dir.join("stub-drawer");
    std::fs::write(
        &path,
        "#!/bin/sh\n: > \"$(dirname \"$0\")/ran\"\nprintf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\'\n",
    )
    .unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// A program that draws a 2×2 px picture over 4×2 cells whose pixels are
/// its first argument's file's text (base64 RGB), so a test can change what
/// it draws by writing the file.
fn file_drawer(dir: &std::path::Path) -> String {
    use std::os::unix::fs::PermissionsExt;
    let path = dir.join("file-drawer");
    std::fs::write(
        &path,
        "#!/bin/sh\nprintf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;%s\\033\\\\' \"$(cat \"$1\")\"\n",
    )
    .unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// `file_drawer`'s file for a picture all red, and all blue.
const RED_PIXELS: &str = "/wAA/wAA/wAA/wAA";
const BLUE_PIXELS: &str = "AAD/AAD/AAD/AAD/\n";

/// The screen rows showing the picture, top to bottom, each with how many
/// of its cells do.
fn picture_rows(h: &EditorTestHarness) -> Vec<(u16, usize)> {
    picture_rows_of(h, ratatui::style::Color::Rgb(255, 0, 0))
}

/// The screen rows showing a picture all `colour`, top to bottom, each with
/// how many of its cells do.
fn picture_rows_of(h: &EditorTestHarness, colour: ratatui::style::Color) -> Vec<(u16, usize)> {
    let buf = h.buffer();
    let mut rows = Vec::new();
    for y in buf.area.top()..buf.area.bottom() {
        let n = (buf.area.left()..buf.area.right())
            .filter(|&x| {
                let c = &buf[(x, y)];
                c.symbol() == "▀" && c.fg == colour && c.bg == colour
            })
            .count();
        if n > 0 {
            rows.push((y, n));
        }
    }
    rows
}

/// The leftmost screen column showing the picture.
fn picture_left(h: &EditorTestHarness) -> Option<u16> {
    let buf = h.buffer();
    (buf.area.left()..buf.area.right()).find(|&x| {
        (buf.area.top()..buf.area.bottom()).any(|y| {
            let c = &buf[(x, y)];
            c.symbol() == "▀" && c.fg == ratatui::style::Color::Rgb(255, 0, 0)
        })
    })
}

/// Where the image's line is, the picture's rows, and where the line after
/// the picture is.
type Placed = (u16, Vec<(u16, usize)>, u16);

fn row_of(h: &EditorTestHarness, text: &str) -> Option<u16> {
    h.screen_to_string()
        .lines()
        .position(|l| l.contains(text))
        .map(|r| r as u16)
}

fn harness(
    plugin: &str,
    settings: serde_json::Value,
) -> (EditorTestHarness, tempfile::TempDir, std::path::PathBuf) {
    harness_with(plugin, settings, |config| {
        config.editor.external_image_programs = true
    })
}

/// [`harness`], with the editor's config changed by `configure` first.
fn harness_with(
    plugin: &str,
    settings: serde_json::Value,
    configure: impl FnOnce(&mut Config),
) -> (EditorTestHarness, tempfile::TempDir, std::path::PathBuf) {
    init_tracing_from_env();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project");
    std::fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, plugin);
    copy_plugin_lib(&plugins_dir);
    let mut config = Config::default();
    config.plugins.insert(
        plugin.to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings,
        },
    );
    configure(&mut config);
    let h = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new()
            .with_working_dir(project_root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry()
            .with_config(config),
    )
    .unwrap();
    (h, temp_dir, project_root)
}

/// In compose view an image on a line of its own is drawn in the line's
/// place, as a rendered document shows it: from the line's row on, on rows
/// of its own that push the text below it down, at the text's left edge. It
/// moves with its line as the text above changes, gives way to the markup
/// while the cursor is on the line, and goes when compose view does.
#[test]
fn compose_draws_an_image_line_as_its_picture() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "image": { "command": drawer, "args": ["{file}", "{width}", "{height}"] },
        }}),
    );
    std::fs::write(root.join("red.png"), b"not read by the stub").unwrap();
    let md = root.join("test.md");
    std::fs::write(
        &md,
        "# Title\n\nIntro.\n\n![red](red.png)\n\nAfter the picture.\n",
    )
    .unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("test.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();

    // The image's line is two rows under "Intro." (a blank line between).
    let placed = |h: &EditorTestHarness| -> Option<Placed> {
        Some((
            row_of(h, "Intro.")? + 2,
            picture_rows(h),
            row_of(h, "After the picture.")?,
        ))
    };
    let in_place = |h: &EditorTestHarness| {
        let screen = h.screen_to_string();
        placed(h).is_some_and(|(line, rows, after)| {
            rows == vec![(line, 4), (line + 1, 4)] && after > line + 1
        }) && !screen.contains("red.png")
    };
    h.wait_until(in_place).unwrap();

    // Its left edge is the text's.
    let intro = h
        .screen_to_string()
        .lines()
        .find(|l| l.contains("Intro."))
        .unwrap()
        .to_string();
    let text_col = intro.chars().take_while(|c| *c == ' ').count() as u16;
    assert_eq!(picture_left(&h), Some(text_col), "{}", h.screen_to_string());

    // A line typed above it: the picture goes down with its line.
    let (line, _, _) = placed(&h).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.type_text("Above.\n").unwrap();
    h.wait_until(|h| in_place(h) && placed(h).is_some_and(|(moved, ..)| moved == line + 1))
        .unwrap();

    // The cursor on its line: the markup, to edit, and no picture.
    // (Down moves by the rows compose view shows: press it until the
    // cursor is on the image's line, the sixth.)
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    while !h.screen_to_string().contains("Ln 6,") {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        assert!(
            !h.screen_to_string().contains("Ln 7,"),
            "passed the image's line"
        );
    }
    h.wait_until(|h| {
        h.screen_to_string().contains("![red](red.png)") && picture_rows(h).is_empty()
    })
    .unwrap();
    // Off it again, a line further down: the picture.
    while !h.screen_to_string().contains("Ln 8,") {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.wait_until(in_place).unwrap();

    // Out of compose view: the link as written, and no picture.
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| {
        h.screen_to_string().contains("![red](red.png)") && picture_rows(h).is_empty()
    })
    .unwrap();
}

/// Opened, an image file shows as its picture, under a line naming it,
/// in place of its bytes.
#[test]
fn an_image_file_opens_as_its_picture() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "image_viewer",
        serde_json::json!({ "command": drawer, "args": ["{file}"] }),
    );
    let png = root.join("red.png");
    std::fs::write(&png, b"\x89PNG\r\n\x1a\nnot really").unwrap();
    h.open_file(&png).unwrap();
    // Under a line with its name (below the tab bar, which names it too).
    h.wait_until(|h| {
        let name_row = h
            .screen_to_string()
            .lines()
            .enumerate()
            .skip(2)
            .find(|(_, l)| l.contains("red.png"))
            .map(|(r, _)| r as u16);
        name_row.is_some_and(|line| picture_rows(h) == vec![(line + 1, 4), (line + 2, 4)])
    })
    .unwrap();
    // The bytes are not shown: the file's buffer gave way to the picture.
    assert!(!h.screen_to_string().contains("not really"));
}

/// An image file's picture is drawn again by its program when the file
/// changes on disk, in the same place.
#[test]
fn an_image_files_picture_follows_the_file() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = file_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "image_viewer",
        serde_json::json!({ "command": drawer, "args": ["{file}"] }),
    );
    let png = root.join("pixels.png");
    std::fs::write(&png, RED_PIXELS).unwrap();
    h.open_file(&png).unwrap();
    h.wait_until(|h| picture_rows(h).len() == 2).unwrap();
    let red = picture_rows(&h);

    std::fs::write(&png, BLUE_PIXELS).unwrap();
    let blue = ratatui::style::Color::Rgb(0, 0, 255);
    h.wait_until(|h| picture_rows_of(h, blue) == red && picture_rows(h).is_empty())
        .unwrap();
}

/// In compose view, an image's picture is drawn again when its file
/// changes on disk.
#[test]
fn compose_draws_an_image_again_when_its_file_changes() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = file_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "image": { "command": drawer, "args": ["{file}"] },
        }}),
    );
    let png = root.join("pixels.png");
    std::fs::write(&png, RED_PIXELS).unwrap();
    let md = root.join("test.md");
    std::fs::write(
        &md,
        "# Title\n\n![pixels](pixels.png)\n\nAfter the picture.\n",
    )
    .unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("test.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| picture_rows(h).len() == 2).unwrap();
    let red = picture_rows(&h);

    std::fs::write(&png, BLUE_PIXELS).unwrap();
    let blue = ratatui::style::Color::Rgb(0, 0, 255);
    h.wait_until(|h| picture_rows_of(h, blue) == red && picture_rows(h).is_empty())
        .unwrap();
}

/// A program that draws nothing leaves the file open as bytes, and the
/// status bar says so (its start: the bar cuts the program's message).
#[test]
fn an_image_file_the_program_cannot_draw_stays_as_bytes() {
    let (mut h, _tmp, root) = harness(
        "image_viewer",
        serde_json::json!({ "command": "sh", "args": ["-c", "echo cannot read it"] }),
    );
    let png = root.join("broken.png");
    std::fs::write(&png, b"\x89PNG\r\n\x1a\nnot really").unwrap();
    h.open_file(&png).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("not really") && s.contains("broken.png not shown as a")
    })
    .unwrap();
    assert!(picture_rows(&h).is_empty());
}

/// Scrolled a row at a time past a picture, the rows of it still in the
/// pane keep showing: with its line at the pane's top row, and with its
/// line just above the pane (its second row at the top).
#[test]
fn a_picture_scrolled_partly_off_the_top_shows_what_is_left() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "image": { "command": drawer, "args": ["{file}"] },
        }}),
    );
    std::fs::write(root.join("red.png"), b"not read by the stub").unwrap();
    let md = root.join("test.md");
    let mut text = String::from("# Title\n\n");
    for n in 0..6 {
        text.push_str(&format!("Para {n}.\n\n"));
    }
    text.push_str("![red](red.png)\n\nAfter the picture.\n\n");
    for n in 0..40 {
        text.push_str(&format!("Tail {n}.\n\n"));
    }
    std::fs::write(&md, text).unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("test.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| picture_rows(h).len() == 2).unwrap();

    // The pane's first row: the one under the tab bar.
    let top = row_of(&h, "test.md").unwrap() + 1;
    // The picture is on the image's line and the row under it, which are
    // three and two rows above "After the picture." (a blank line between).
    let expected = |h: &EditorTestHarness| -> Option<Vec<(u16, usize)>> {
        let after = row_of(h, "After the picture.")?;
        Some(
            [after.checked_sub(3), after.checked_sub(2)]
                .into_iter()
                .flatten()
                .filter(|&r| r >= top)
                .map(|r| (r, 4))
                .collect(),
        )
    };
    let mut steps = 0;
    while row_of(&h, "After the picture.").is_some_and(|r| r > top) {
        h.send_key(KeyCode::Down, KeyModifiers::CONTROL).unwrap();
        h.render().unwrap();
        let want = expected(&h).unwrap();
        h.wait_until(|h| picture_rows(h) == want)
            .unwrap_or_else(|e| panic!("after {} rows scrolled: {e}", steps + 1));
        steps += 1;
        assert!(steps < 60, "never scrolled past the picture");
    }
}

/// Scrolled a row at a time into view from below, a picture shows the rows
/// of it inside the pane: its top row first, on the image's line.
#[test]
fn a_picture_scrolled_in_from_the_bottom_shows_what_is_in_view() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "image": { "command": drawer, "args": ["{file}"] },
        }}),
    );
    std::fs::write(root.join("red.png"), b"not read by the stub").unwrap();
    let md = root.join("test.md");
    let mut text = String::from("# Title\n\n");
    for n in 0..20 {
        text.push_str(&format!("Para {n}.\n\n"));
    }
    text.push_str("![red](red.png)\n\nAfter the picture.\n\n");
    for n in 0..40 {
        text.push_str(&format!("Tail {n}.\n\n"));
    }
    std::fs::write(&md, text).unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("test.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_for_screen_contains("Para 0.").unwrap();

    // The pane's last row: the one above the status bar.
    let bottom = row_of(&h, "Markdown").unwrap() - 1;
    // The image's line is two rows under the last paragraph before it.
    let expected = |h: &EditorTestHarness| -> Option<Vec<(u16, usize)>> {
        let line = row_of(h, "Para 19.")? + 2;
        Some(
            [line, line + 1]
                .into_iter()
                .filter(|&r| r <= bottom)
                .map(|r| (r, 4))
                .collect(),
        )
    };
    let mut steps = 0;
    while row_of(&h, "After the picture.").is_none() {
        h.send_key(KeyCode::Down, KeyModifiers::CONTROL).unwrap();
        h.render().unwrap();
        if let Some(want) = expected(&h) {
            h.wait_until(|h| picture_rows(h) == want)
                .unwrap_or_else(|e| panic!("after {} rows scrolled: {e}", steps + 1));
        }
        steps += 1;
        assert!(steps < 60, "never scrolled to the picture");
    }
}

/// With External Image Programs off (Settings → Editor → Display), as it is
/// by default, no program is run: an image line keeps the line naming the
/// image.
#[test]
fn with_external_image_programs_off_compose_names_the_image() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "image": { "command": drawer, "args": ["{file}"] },
        }}),
        |_| {},
    );
    std::fs::write(root.join("red.png"), b"not read by the stub").unwrap();
    let md = root.join("test.md");
    std::fs::write(&md, "# Title\n\n![red](red.png)\n\nAfter.\n").unwrap();
    h.open_file(&md).unwrap();
    h.wait_for_screen_contains("test.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_for_screen_contains("Image: red — red.png").unwrap();
    // Nothing still to come: the plugin has done all it will.
    h.wait_for_async_quiescence(10).unwrap();
    assert!(picture_rows(&h).is_empty());
    assert!(
        !tools.path().join("ran").exists(),
        "the image program was run"
    );
}

/// A `width` × `height` PNG, all red.
fn red_png(width: u32, height: u32) -> Vec<u8> {
    solid_png(width, height, [255, 0, 0])
}

/// A `width` × `height` PNG, all `rgb`.
fn solid_png(width: u32, height: u32, rgb: [u8; 3]) -> Vec<u8> {
    let mut bytes = Vec::new();
    let mut encoder = png::Encoder::new(&mut bytes, width, height);
    encoder.set_color(png::ColorType::Rgb);
    let pixels: Vec<u8> = std::iter::repeat_n(rgb, (width * height) as usize)
        .flatten()
        .collect();
    encoder
        .write_header()
        .unwrap()
        .write_image_data(&pixels)
        .unwrap();
    bytes
}

/// With External Image Programs off, as it is by default, an image file of
/// a format the editor reads opens as its picture, read by the editor: no
/// program is run.
#[test]
fn with_external_image_programs_off_an_image_file_is_read_by_the_editor() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "image_viewer",
        serde_json::json!({ "command": drawer, "args": ["{file}"] }),
        |_| {},
    );
    let png = root.join("red.png");
    std::fs::write(&png, red_png(40, 40)).unwrap();
    h.open_file(&png).unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
    // The bytes gave way to the picture.
    assert!(!h.screen_to_string().contains("PNG"));
    assert!(
        !tools.path().join("ran").exists(),
        "the image program was run"
    );
}

/// An image file taller than its pane, opened before the pane was laid out
/// (as one named on the command line is): drawn to fit the pane once it is,
/// and again to fit a smaller window. A picture sized for the whole window
/// didn't fit under the line naming the file, and was not drawn at all.
#[test]
fn an_image_file_is_drawn_to_fit_its_pane_and_refit_when_it_changes() {
    let (mut h, _tmp, root) = harness_with("image_viewer", serde_json::json!({}), |_| {});
    let png = root.join("tall.png");
    std::fs::write(&png, red_png(200, 2000)).unwrap();
    h.open_file(&png).unwrap();
    // From the row under the line naming the file to the pane's last row.
    let fills_pane = |h: &EditorTestHarness| {
        let rows = picture_rows(h);
        let (pane_top, pane_bottom) = h.content_area_rows();
        rows.first()
            .is_some_and(|r| usize::from(r.0) == pane_top + 1)
            && rows.last().is_some_and(|r| usize::from(r.0) == pane_bottom)
    };
    h.wait_until(fills_pane).unwrap();
    let tall = picture_rows(&h).len();
    h.resize(100, 16).unwrap();
    h.wait_until(|h| fills_pane(h) && picture_rows(h).len() < tall)
        .unwrap();
}

/// A document of more images than are read at once and wait to be (two
/// and eight), jumped through before they are read: the images in view
/// at the end show, and so do those at the top again, though their reading
/// may have been dropped from the queue on the way.
#[test]
fn compose_shows_the_images_in_view_after_jumping_through_many() {
    let (mut h, _tmp, root) = harness_with("markdown_compose", serde_json::json!({}), |_| {});
    let mut md = String::from("# Many\n\n");
    for n in 0..40 {
        std::fs::write(root.join(format!("i{n}.png")), red_png(20, 20)).unwrap();
        md.push_str(&format!("![i{n}](i{n}.png)\n\n"));
    }
    md.push_str("After.\n");
    let path = root.join("many.md");
    std::fs::write(&path, md).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("many.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    // A picture on every third row from the first image's, to the pane's end.
    let all_in_view = |h: &EditorTestHarness| {
        let rows = picture_rows(h);
        rows.len() >= 7 && rows.windows(2).all(|w| w[1].0 == w[0].0 + 3)
    };
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_for_screen_contains("After.").unwrap();
    h.wait_until(all_in_view).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_for_screen_contains("# Many").unwrap();
    h.wait_until(|h| all_in_view(h) && picture_rows(h).len() == 8)
        .unwrap();
}

/// With the viewer's `built_in` off, and External Image Programs off as by
/// default, an image file the editor could read opens as its bytes.
#[test]
fn with_built_in_off_an_image_file_opens_as_bytes() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "image_viewer",
        serde_json::json!({ "built_in": false, "command": drawer, "args": ["{file}"] }),
        |_| {},
    );
    let png = root.join("red.png");
    std::fs::write(&png, red_png(40, 40)).unwrap();
    h.open_file(&png).unwrap();
    h.wait_for_screen_contains("PNG").unwrap();
    h.wait_for_async_quiescence(10).unwrap();
    assert!(picture_rows(&h).is_empty());
    assert!(!h.screen_to_string().contains("not shown as a picture"));
    assert!(
        !tools.path().join("ran").exists(),
        "the image program was run"
    );
}

/// With the viewer's `built_in` off and External Image Programs on, the
/// program draws an image file the editor could have read.
#[test]
fn with_built_in_off_the_program_draws_the_image_file() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness(
        "image_viewer",
        serde_json::json!({ "built_in": false, "command": drawer, "args": ["{file}"] }),
    );
    let png = root.join("red.png");
    std::fs::write(&png, red_png(40, 40)).unwrap();
    h.open_file(&png).unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
    assert!(
        tools.path().join("ran").exists(),
        "the image program was not run"
    );
}

/// With External Image Programs off, a file the editor can't read (not the
/// image its name says) stays open as its bytes, the status bar says why,
/// and no program is run in its place.
#[test]
fn with_external_image_programs_off_a_file_the_editor_cannot_read_stays_as_bytes() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "image_viewer",
        serde_json::json!({ "command": drawer, "args": ["{file}"] }),
        |_| {},
    );
    let png = root.join("red.png");
    std::fs::write(&png, b"\x89PNG\r\n\x1a\nnot really").unwrap();
    h.open_file(&png).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("not really") && s.contains("red.png not shown as a")
    })
    .unwrap();
    h.wait_for_async_quiescence(10).unwrap();
    assert!(picture_rows(&h).is_empty());
    assert!(
        !tools.path().join("ran").exists(),
        "the image program was run"
    );
}

/// With External Image Programs off, a format only a program reads (TIFF)
/// opens as its bytes, with no program run and nothing said about it.
#[test]
fn with_external_image_programs_off_a_tiff_opens_as_bytes() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = stub_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "image_viewer",
        serde_json::json!({ "command": drawer, "args": ["{file}"] }),
        |_| {},
    );
    let tiff = root.join("red.tiff");
    std::fs::write(&tiff, b"II*\0not really").unwrap();
    h.open_file(&tiff).unwrap();
    h.wait_for_screen_contains("not really").unwrap();
    h.wait_for_async_quiescence(10).unwrap();
    assert!(picture_rows(&h).is_empty());
    assert!(!h.screen_to_string().contains("not shown as a picture"));
    assert!(
        !tools.path().join("ran").exists(),
        "the image program was run"
    );
}

/// A `png` renderer: draws a 40×40 px red picture whatever its block holds,
/// and keeps the block's text in a `seen` file beside itself.
fn png_drawer(dir: &std::path::Path) -> String {
    use std::os::unix::fs::PermissionsExt;
    const RED_PNG: &str = "\\211\\120\\116\\107\\015\\012\\032\\012\\000\\000\\000\\015\\111\\110\\104\\122\\000\\000\\000\\050\\000\\000\\000\\050\\010\\002\\000\\000\\000\\003\\234\\057\\072\\000\\000\\000\\054\\111\\104\\101\\124\\170\\332\\355\\315\\261\\011\\000\\000\\010\\300\\260\\376\\377\\264\\076\\041\\270\\004\\262\\247\\251\\027\\211\\305\\142\\261\\130\\054\\026\\213\\305\\142\\261\\130\\054\\026\\213\\305\\167\\026\\252\\365\\072\\033\\335\\225\\063\\373\\000\\000\\000\\000\\111\\105\\116\\104\\256\\102\\140\\202";
    let path = dir.join("png-drawer");
    std::fs::write(
        &path,
        format!("#!/bin/sh\ncp \"$1\" \"$(dirname \"$0\")/seen\"\nprintf '{RED_PNG}' > \"$2\"\n"),
    )
    .unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// Markdown in dual mode, its ` ```pic ` blocks drawn by [`png_drawer`]; the
/// source pane is on the left and has the focus.
fn dual_with_pictures(md: &str) -> (EditorTestHarness, tempfile::TempDir, tempfile::TempDir) {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = png_drawer(tools.path());
    let (mut h, tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "pic": { "command": drawer, "args": ["{file}", "{out}"], "output": "png" }
        } }),
        |_| {},
    );
    let path = root.join("doc.md");
    std::fs::write(&path, md).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Source/Compose Dual Mode")
        .unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
    (h, tmp, tools)
}

/// Whether the right half of the screen, the composed pane, shows `text`.
fn composed_has(h: &EditorTestHarness, text: &str) -> bool {
    h.screen_to_string()
        .lines()
        .any(|l| l.chars().skip(52).collect::<String>().contains(text))
}

/// Editing a picture's block in dual mode's source pane leaves the composed
/// pane showing the picture, drawn again from the new source, and never the
/// edited line as code: here past a blank line in the block, where the edit's
/// lines reach the plugin without the block's fences.
#[test]
fn a_picture_blocks_lines_stay_under_it_while_its_source_is_edited() {
    let (mut h, _tmp, tools) = dual_with_pictures("# Doc\n\n```pic\nalpha\n\nbeta\n```\n\nTail.\n");
    assert!(!composed_has(&h, "alpha") && !composed_has(&h, "beta"));
    for _ in 0..5 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    h.type_text("X").unwrap();
    let seen = tools.path().join("seen");
    h.wait_until(|h| {
        std::fs::read_to_string(&seen).is_ok_and(|s| s.contains("betaX"))
            && h.screen_to_string().contains("betaX")
    })
    .unwrap();
    h.wait_for_async_quiescence(10).unwrap();
    assert!(
        !picture_rows(&h).is_empty(),
        "the picture went:\n{}",
        h.screen_to_string()
    );
    assert!(
        !composed_has(&h, "beta") && !composed_has(&h, "alpha"),
        "the block's source shows in the composed pane:\n{}",
        h.screen_to_string()
    );
}

/// A block that stops being a picture, its language changed to one with no
/// renderer, is shown as the code block it now is, all of it: the lines past
/// its blank line, which the edit's lines don't reach, included.
#[test]
fn a_block_that_stops_being_a_picture_shows_all_its_code() {
    let (mut h, _tmp, _tools) =
        dual_with_pictures("# Doc\n\n```pic\nalpha\n\nbeta\n```\n\nTail.\n");
    for _ in 0..2 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    for _ in 0..3 {
        h.send_key(KeyCode::Backspace, KeyModifiers::NONE).unwrap();
    }
    h.type_text("txt").unwrap();
    h.wait_until(|h| {
        composed_has(h, "alpha") && composed_has(h, "beta") && picture_rows(h).is_empty()
    })
    .unwrap();
}

/// In compose view, a block drawn as a picture shows its source while the
/// cursor is in it, and the picture of what it says so far under the source,
/// clear of it: drawn again as the block is typed, without the cursor having
/// to leave. Leaving the block puts the picture back in its place.
#[test]
fn a_picture_shows_under_its_source_while_the_cursor_is_in_its_block() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = png_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "pic": { "command": drawer, "args": ["{file}", "{out}"], "output": "png" }
        } }),
        |_| {},
    );
    let path = root.join("doc.md");
    std::fs::write(&path, "# Doc\n\n```pic\nalpha\n```\n\nTail.\n").unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    // The cursor at the end of the block's line, then compose view.
    for _ in 0..3 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty() && h.screen_to_string().contains("alpha"))
        .unwrap();

    h.type_text("X").unwrap();
    let seen = tools.path().join("seen");
    let under_source = |h: &EditorTestHarness| {
        let Some(text) = row_of(h, "alphaX") else {
            return false;
        };
        // Under the line and the closing fence after it, and above the
        // rest of the document where it is in view.
        let tail = row_of(h, "Tail.").unwrap_or(u16::MAX);
        let rows = picture_rows(h);
        !rows.is_empty() && rows.iter().all(|&(y, _)| y > text + 1 && y < tail)
    };
    h.wait_until(|h| {
        std::fs::read_to_string(&seen).is_ok_and(|s| s.contains("alphaX")) && under_source(h)
    })
    .unwrap();

    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty() && !h.screen_to_string().contains("alphaX"))
        .unwrap();
}

/// A block drawn as a picture that ends the file shows its picture: its
/// lines are hidden, the last of them the file's, and the picture goes where
/// they were, above the empty line after the file's last newline.
#[test]
fn a_picture_of_the_files_last_block_shows() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = png_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "pic": { "command": drawer, "args": ["{file}", "{out}"], "output": "png" }
        } }),
        |_| {},
    );
    let path = root.join("doc.md");
    std::fs::write(&path, "# Doc\n\nText.\n\n```pic\nalpha\n```\n").unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| {
        let text = row_of(h, "Text.");
        let rows = picture_rows(h);
        !rows.is_empty()
            && text.is_some_and(|t| rows.iter().all(|&(y, _)| y > t))
            && !h.screen_to_string().contains("alpha")
    })
    .unwrap();
}

/// A png tool that writes frames, `{name}-1.png`, `{name}-2.png`, has its
/// block shown as an animation: the frames in turn, in a loop.
#[test]
fn a_tools_frames_are_shown_in_turn() {
    use std::os::unix::fs::PermissionsExt;
    let tools = tempfile::TempDir::new().unwrap();
    std::fs::write(tools.path().join("red.png"), solid_png(40, 40, [255, 0, 0])).unwrap();
    std::fs::write(
        tools.path().join("blue.png"),
        solid_png(40, 40, [0, 0, 255]),
    )
    .unwrap();
    let drawer = tools.path().join("frames-drawer");
    std::fs::write(
        &drawer,
        "#!/bin/sh\nd=\"$(dirname \"$0\")\"\ncp \"$d/red.png\" \"$1-1.png\"\ncp \"$d/blue.png\" \"$1-2.png\"\n",
    )
    .unwrap();
    std::fs::set_permissions(&drawer, std::fs::Permissions::from_mode(0o755)).unwrap();
    let (mut h, _tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({
            "renderer_tools": { "frames": {
                "command": drawer.to_string_lossy(), "args": ["{name}"], "output": "png", "fps": 10
            } },
            "renderer_languages": { "pic": { "tools": ["frames"] } }
        }),
        |config| config.editor.animations = true,
    );
    let path = root.join("doc.md");
    std::fs::write(&path, "# Doc\n\n```pic\nalpha\n```\n\nTail.\n").unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    let blue = ratatui::style::Color::Rgb(0, 0, 255);
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
    h.wait_until(|h| !picture_rows_of(h, blue).is_empty())
        .unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
}

/// In dual mode, a block the composed pane's own cursor is in shows its
/// source there, and its picture under the source, not over it, while the
/// block is edited in the source pane.
#[test]
fn a_picture_is_under_its_source_in_a_composed_pane_whose_cursor_is_in_it() {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = png_drawer(tools.path());
    let (mut h, _tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "pic": { "command": drawer, "args": ["{file}", "{out}"], "output": "png" }
        } }),
        |_| {},
    );
    let path = root.join("doc.md");
    std::fs::write(&path, "# Doc\n\n```pic\nalpha\n```\n\nTail.\n").unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    // Both panes' cursors at the end of the block's line.
    for _ in 0..3 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    h.run_palette_command("Markdown: Source/Compose Dual Mode")
        .unwrap();
    h.wait_for_prompt_closed().unwrap();
    // Typed in the source pane, which has the focus.
    h.type_text("X").unwrap();
    let seen = tools.path().join("seen");
    h.wait_until(|h| {
        let composed_row = h.screen_to_string().lines().position(|l| {
            l.rsplit_once('│')
                .is_some_and(|(_, right)| right.contains("alphaX"))
        });
        let rows = picture_rows(h);
        std::fs::read_to_string(&seen).is_ok_and(|s| s.contains("alphaX"))
            && composed_row.is_some_and(|text| {
                // Under the line and the closing fence after it.
                !rows.is_empty() && rows.iter().all(|&(y, _)| y as usize > text + 1)
            })
    })
    .unwrap();
}

/// Compose view with `md` open, its ` ```pic ` blocks drawn by
/// [`png_drawer`], the cursor at the start and the pictures drawn.
fn composed_with_pictures(md: &str) -> (EditorTestHarness, tempfile::TempDir, tempfile::TempDir) {
    let tools = tempfile::TempDir::new().unwrap();
    let drawer = png_drawer(tools.path());
    let (mut h, tmp, root) = harness_with(
        "markdown_compose",
        serde_json::json!({ "renderers": {
            "pic": { "command": drawer, "args": ["{file}", "{out}"], "output": "png" }
        } }),
        |_| {},
    );
    let path = root.join("doc.md");
    std::fs::write(&path, md).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| !picture_rows(h).is_empty()).unwrap();
    (h, tmp, tools)
}

/// Down walks into a block drawn as a picture, line by line, rather than
/// over it: the block's lines are hidden and have no rows, so moving by rows
/// used to go from the line above it straight to the line below, and its
/// source could not be reached from the keyboard. The cursor on the opening
/// fence shows the source; past the closing one it is hidden again.
#[test]
fn down_steps_into_a_picture_blocks_source() {
    // Bytes: `# Doc` 0, blank 6, fence 7, `alpha` 14, fence 20, blank 24,
    // `Tail.` 25.
    let (mut h, _tmp, _tools) = composed_with_pictures("# Doc\n\n```pic\nalpha\n```\n\nTail.\n");
    assert!(!h.screen_to_string().contains("alpha"));
    for (expected, shows_source) in [
        (6, false),
        (7, true),
        (14, true),
        (20, true),
        (24, false),
        (25, false),
    ] {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| {
            h.cursor_position() == expected
                && h.screen_to_string().contains("alpha") == shows_source
        })
        .unwrap();
    }
}

/// Without a blank line before it the block is still stepped into, from
/// the paragraph right above it.
#[test]
fn down_steps_into_a_picture_block_right_under_a_paragraph() {
    // Bytes: `Text.` 0, fence 6, `alpha` 13, fence 19, `Tail.` 23.
    let (mut h, _tmp, _tools) = composed_with_pictures("Text.\n```pic\nalpha\n```\nTail.\n");
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.cursor_position() == 6 && h.screen_to_string().contains("alpha"))
        .unwrap();
}

/// Up from below a block drawn as a picture stops on its closing fence,
/// which shows its source, and goes on up through it.
#[test]
fn up_steps_into_a_picture_blocks_source_from_below() {
    let (mut h, _tmp, _tools) = composed_with_pictures("# Doc\n\n```pic\nalpha\n```\n\nTail.\n");
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| h.cursor_position() == 31).unwrap();
    for (expected, shows_source) in [
        (25, false),
        (24, false),
        (20, true),
        (14, true),
        (7, true),
        (6, false),
    ] {
        h.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| {
            h.cursor_position() == expected
                && h.screen_to_string().contains("alpha") == shows_source
        })
        .unwrap();
    }
}
