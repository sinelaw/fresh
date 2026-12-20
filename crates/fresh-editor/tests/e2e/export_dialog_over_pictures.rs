//! E2E test: a composed document's picture does not show through the
//! Export dialog opened over it.
//!
//! On a screen that draws pictures itself (the GUI, an outer kitty) a
//! picture goes over the frame's cells after the frame, so the frame must
//! leave out what a layer covers. The dialog's empty cells are blank on the
//! editor's own background — the very cells the pane left under its
//! picture — so the cells alone can't say they were painted over; the
//! picture showed through every blank cell of the dialog. Here the outer
//! terminal is a kitty, whose placements say where each picture went.
#![cfg(unix)]

use super::typst_compose::RED_PNG;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use fresh::input::keybindings::Action;
use std::collections::HashMap;

/// The picture tall enough to reach well into the dialog's box.
const DOC: &str = "# Doc\n\n![red](red.png)\n\nTail.\n";

/// The outer kitty's placements, from the image output of each frame:
/// (image, placement) → (column, row, columns, rows). A picture at its
/// natural size names no cells, only pixels: it takes its corner cell (a
/// piece left showing in the box has its corner there).
#[derive(Default)]
struct Placements(HashMap<(String, String), (u16, u16, u16, u16)>);

impl Placements {
    fn read(&mut self, out: &[u8]) {
        let out = String::from_utf8_lossy(out);
        let mut before = "";
        for (n, chunk) in out.split("\x1b_G").enumerate() {
            if n > 0 {
                let control = &chunk[..chunk.find(&[';', '\x1b'][..]).unwrap_or(chunk.len())];
                let key = |k: &str| {
                    control
                        .split(',')
                        .find_map(|kv| kv.strip_prefix(k).and_then(|v| v.strip_prefix('=')))
                        .unwrap_or("")
                        .to_string()
                };
                let num = |k: &str| key(k).parse::<u16>().unwrap_or(1).max(1);
                match (key("a").as_str(), key("d").as_str()) {
                    ("p", _) if key("U").is_empty() => {
                        let cup = before.rsplit("\x1b[").next().unwrap();
                        let (row, col) = cup.strip_suffix('H').unwrap().split_once(';').unwrap();
                        let at = (
                            col.parse::<u16>().unwrap() - 1,
                            row.parse::<u16>().unwrap() - 1,
                        );
                        self.0
                            .insert((key("i"), key("p")), (at.0, at.1, num("c"), num("r")));
                    }
                    ("d", "i") => {
                        self.0.remove(&(key("i"), key("p")));
                    }
                    ("d", "I") => {
                        let image = key("i");
                        self.0.retain(|(i, _), _| *i != image);
                    }
                    _ => {}
                }
            }
            before = chunk;
        }
    }
}

/// The dialog's box on screen, `(left, top, right, bottom)` inclusive, found
/// by its title on the top edge and its corners.
fn dialog_box(h: &EditorTestHarness) -> Option<(u16, u16, u16, u16)> {
    let rows: Vec<Vec<String>> = {
        let buf = h.buffer();
        (buf.area.top()..buf.area.bottom())
            .map(|y| {
                (buf.area.left()..buf.area.right())
                    .map(|x| buf[(x, y)].symbol().to_string())
                    .collect()
            })
            .collect()
    };
    let top = rows
        .iter()
        .position(|r| r.concat().contains("Export doc.md"))?;
    let row = &rows[top];
    let left = row.iter().position(|s| s == "┌" || s == "╭")?;
    let right = row.iter().rposition(|s| s == "┐" || s == "╮")?;
    let bottom = (top + 1..rows.len()).find(|&y| rows[y][left] == "└" || rows[y][left] == "╰")?;
    Some((left as u16, top as u16, right as u16, bottom as u16))
}

#[test]
fn a_picture_does_not_show_through_the_export_dialog() {
    init_tracing_from_env();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    std::fs::write(
        root.join("make-png"),
        format!("printf '{RED_PNG}' > red.png\n"),
    )
    .unwrap();
    let made = std::process::Command::new("sh")
        .arg("make-png")
        .current_dir(&root)
        .status()
        .unwrap();
    assert!(made.success());

    let mut h = EditorTestHarness::create(
        120,
        40,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.editor_mut()
        .configure_terminal_graphics(|name| (name == "TERM").then(|| "xterm-kitty".to_string()));
    h.editor_mut()
        .dispatch_action_for_tests(Action::WorkspaceTrustTrust);
    let path = root.join("doc.md");
    std::fs::write(&path, DOC).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    h.run_palette_command("Markdown: Toggle Compose").unwrap();
    h.wait_for_prompt_closed().unwrap();

    // The picture is on screen, placed on the outer kitty.
    let mut placed = Placements::default();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
    while placed.0.is_empty() {
        assert!(
            std::time::Instant::now() < deadline,
            "the picture was never placed:\n{}",
            h.screen_to_string()
        );
        h.process_async_and_render().unwrap();
        placed.read(&h.editor_mut().take_graphics_output());
        std::thread::sleep(std::time::Duration::from_millis(20));
    }

    let before = placed.0.clone();

    h.editor_mut()
        .dispatch_action_for_tests(Action::PluginAction("markdownExport".to_string()));
    h.wait_until(|h| dialog_box(h).is_some()).unwrap();
    // A frame or two more, for the dialog's form to settle.
    h.render().unwrap();
    h.render().unwrap();
    placed.read(&h.editor_mut().take_graphics_output());

    let (l, t, r, b) = dialog_box(&h).unwrap();
    let in_box =
        |&(x, y, c, rows): &(u16, u16, u16, u16)| x <= r && x + c > l && y <= b && y + rows > t;
    // Else the test proves nothing: the picture was under the box to begin
    // with.
    assert!(
        before.values().any(in_box),
        "the picture {before:?} is not under the dialog's box ({l}, {t})..=({r}, {b})\n{}",
        h.screen_to_string()
    );
    for (key, &(x, y, c, rows)) in placed.0.iter() {
        assert!(
            !in_box(&(x, y, c, rows)),
            "placement {key:?} at ({x}, {y}) of {c}x{rows} cells shows through the \
             dialog's box ({l}, {t})..=({r}, {b})\n{}",
            h.screen_to_string()
        );
    }
}
