//! `editor.getRenderedRows()` hands a plugin the split's rows as drawn.
//!
//! The test compares what the plugin received with what is on screen: a
//! wrapped line's continuation row, the gutter in front of it, and the byte
//! the row starts at. A plugin that rebuilt the view from the buffer itself
//! would see one long logical line here, not two rows.

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;

const LONG_LINE: &str = "alpha bravo charlie delta echo foxtrot golf hotel india juliet \
kilo lima mike november oscar papa quebec romeo sierra tango uniform victor whiskey \
xray yankee zulu one two three four five six seven eight nine ten eleven twelve \
thirteen fourteen fifteen sixteen seventeen eighteen nineteen twenty";

const PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

globalThis.rendered_rows_probe = async function(): Promise<void> {
    const pane = await editor.getRenderedRows();
    if (!pane) {
        editor.setStatus("RR none");
        return;
    }
    const text = (r: number): string =>
        pane.rows[r].cells.slice(pane.gutterWidth).map((c) => c.ch).join("");
    const full = pane.rows.every((row) => row.cells.length === pane.width);
    // The palette the command was run from must not be in the rows.
    const palette = pane.rows.some((row) => row.cells.map((c) => c.ch).join("").includes("Probe getRendered"));
    editor.setStatus(
        `RR g=${pane.gutterWidth} full=${full} h=${pane.rows.length === pane.height} pal=${palette}` +
        ` r0=[${text(0).slice(0, 11)}] r1=[${text(1).slice(0, 11)}] sb1=${pane.rows[1].sourceByte}`
    );
};

editor.registerCommand("Test: Rendered Rows", "Probe getRenderedRows", "rendered_rows_probe", null);
editor.setStatus("Rendered rows plugin loaded");
"#;

#[test]
fn get_rendered_rows_returns_the_wrapped_rows_as_drawn() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    fs::write(plugins_dir.join("rendered_rows_probe.ts"), PLUGIN).unwrap();

    let file = project_root.join("long.txt");
    fs::write(&file, format!("{LONG_LINE}\nshort\n")).unwrap();

    // Wide enough for the status messages to show in full (narrower, the
    // status bar shortens them); the long line still wraps (line wrap is on
    // by default).
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(160, 20, Default::default(), project_root)
            .unwrap();
    harness.open_file(&file).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Rendered rows plugin loaded"))
        .unwrap();

    // What the user sees: the first line's first row, and the row under it,
    // which is the start of the wrapped continuation.
    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    let first = lines
        .iter()
        .position(|l| l.contains("alpha bravo"))
        .expect("the long line is on screen");
    let after_gutter = |l: &str| -> String {
        let (_, text) = l.split_once("│ ").expect("a gutter separator");
        text.chars().take(11).collect()
    };
    let row0 = after_gutter(lines[first]);
    let row1 = after_gutter(lines[first + 1]);
    assert!(
        LONG_LINE.contains(row1.trim_end()) && !row1.trim().is_empty() && row1 != row0,
        "the long line should wrap onto a second row:\n{screen}"
    );
    let row1_byte = LONG_LINE
        .find(row1.trim_end())
        .expect("the continuation row is part of the long line");

    // Run it from the palette: the request is sent while the palette is
    // still painted over the pane, and must be answered without it.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Test: Rendered Rows").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Probe getRenderedRows"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("RR g="))
        .unwrap();

    let screen = harness.screen_to_string();
    let expected = format!("full=true h=true pal=false r0=[{row0}] r1=[{row1}] sb1={row1_byte}");
    assert!(
        screen.contains(&expected),
        "expected the probe to report `{expected}`:\n{screen}"
    );
    assert!(
        !screen.contains("RR g=0 "),
        "the gutter is part of the rows and has a width:\n{screen}"
    );
}
