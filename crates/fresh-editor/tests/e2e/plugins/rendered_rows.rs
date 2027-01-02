//! `editor.getRenderedRows()` hands a plugin a split's rows as drawn.
//!
//! Each test runs a probe command that reports what the plugin received,
//! and compares it with what is on screen:
//! - a wrapped line's continuation row, the gutter in front of it and the
//!   byte the row starts at (a plugin that rebuilt the view from the buffer
//!   would see one long logical line, not two rows);
//! - a split named by id, and `null` for a split hidden behind a maximized
//!   one (its view still holds the rectangle it last drew);
//! - compose mode, where the gutter is not at the pane's left edge;
//! - a window embed of the same window (painted later in the frame, over its
//!   own copy of the leaves), which must not change the answer;
//! - a focused buffer group, whose panel is the active split.

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::path::PathBuf;

const LONG_LINE: &str = "alpha bravo charlie delta echo foxtrot golf hotel india juliet \
kilo lima mike november oscar papa quebec romeo sierra tango uniform victor whiskey \
xray yankee zulu one two three four five six seven eight nine ten eleven twelve \
thirteen fourteen fifteen sixteen seventeen eighteen nineteen twenty";

const PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

const rowText = (cells: RenderedCell[]): string => cells.map((c) => c.ch).join("");

// The active split's top two rows, after the gutter.
globalThis.rendered_rows_probe = async function(): Promise<void> {
    const pane = await editor.getRenderedRows();
    if (!pane) {
        editor.setStatus("RR none");
        return;
    }
    const text = (r: number): string =>
        rowText(pane.rows[r].cells.slice(pane.gutterStart + pane.gutterWidth));
    const full = pane.rows.every((row) => row.cells.length === pane.width);
    // The palette the command was run from must not be in the rows.
    const palette = pane.rows.some((row) => rowText(row.cells).includes("Probe getRendered"));
    editor.setStatus(
        `RR g=${pane.gutterWidth} full=${full} h=${pane.rows.length === pane.height} pal=${palette}` +
        ` r0=[${text(0).slice(0, 11)}] r1=[${text(1).slice(0, 11)}] sb1=${pane.rows[1].sourceByte}`
    );
};

// Every other split, by id. The ids are remembered from the first run, so a
// later run still asks about a split that has since been hidden.
let others: number[] | null = null;
globalThis.rendered_rows_others = async function(): Promise<void> {
    if (others === null) {
        const active = editor.getActiveSplitId();
        others = editor.listSplits().map((s) => s.splitId).filter((id) => id !== active);
    }
    const out: string[] = [];
    for (const id of others) {
        const pane = await editor.getRenderedRows(id);
        out.push(pane ? `shown:${pane.splitId === id}` : "null");
    }
    editor.setStatus(`RO n=${others.length} ${out.join(",")}`);
};

// Where the gutter and the text of the line holding `alpha bravo` are.
globalThis.rendered_rows_layout = async function(): Promise<void> {
    const pane = await editor.getRenderedRows();
    if (!pane) {
        editor.setStatus("RL none");
        return;
    }
    const row = pane.rows.find((r) => rowText(r.cells).includes("alpha bravo"));
    if (!row) {
        editor.setStatus("RL no row");
        return;
    }
    const start = pane.gutterStart + pane.gutterWidth;
    const pad = row.cells.slice(0, pane.gutterStart).every((c) => c.ch === " ");
    editor.setStatus(
        `RL gs=${pane.gutterStart} pad=${pad} at=${start} t=[${rowText(row.cells.slice(start)).slice(0, 11)}]`
    );
};

// A short summary of the active split's answer: its width and the start of
// its top row's text.
const summary = (tag: string, pane: RenderedPane | null): string =>
    pane
        ? `${tag} w=${pane.width} r0=[${rowText(pane.rows[0].cells.slice(pane.gutterStart + pane.gutterWidth)).slice(0, 10)}]`
        : `${tag} none`;

globalThis.rendered_rows_size = async function(): Promise<void> {
    editor.setStatus(summary("RS", await editor.getRenderedRows()));
};

// Mount a floating widget that embeds this same window, then ask again.
globalThis.rendered_rows_embed = async function(): Promise<void> {
    const spec = { kind: "col", children: [{ kind: "windowEmbed", windowId: editor.activeWindow(), rows: 6, key: "rr-embed" }] };
    editor.mountFloatingWidget(4242, spec, 50, 40);
    await editor.getRenderedRows(); // a frame with the embed painted
    editor.setStatus(summary("RE", await editor.getRenderedRows()));
};

// A buffer group with two text panels; the default split is then its panel.
globalThis.rendered_rows_group = async function(): Promise<void> {
    const layout = JSON.stringify({ type: "split", direction: "h", ratio: 0.5,
        first: { type: "scrollable", id: "left" }, second: { type: "scrollable", id: "right" } });
    const res = await editor.createBufferGroup("*RG*", "rg", layout);
    editor.setVirtualBufferContent(res.panels["left"], [{ text: "GROUPLEFT\n", properties: {} }]);
    editor.setVirtualBufferContent(res.panels["right"], [{ text: "GROUPRIGHT\n", properties: {} }]);
    await editor.getRenderedRows(); // a frame with the group drawn
    const pane = await editor.getRenderedRows();
    const text = pane ? pane.rows.map((r) => rowText(r.cells)).join("|") : "";
    const which = !pane ? "null" : text.includes("GROUPLEFT") ? "left" : text.includes("GROUPRIGHT") ? "right" : "other";
    editor.setStatus(`RG ${which}`);
};

editor.registerCommand("Test: Rendered Rows", "Probe getRenderedRows", "rendered_rows_probe", null);
editor.registerCommand("Test: Rendered Size", "Probe the active split", "rendered_rows_size", null);
editor.registerCommand("Test: Rendered Embed", "Probe under a self embed", "rendered_rows_embed", null);
editor.registerCommand("Test: Rendered Group", "Probe a buffer group", "rendered_rows_group", null);
editor.registerCommand("Test: Rendered Others", "Probe other splits", "rendered_rows_others", null);
editor.registerCommand("Test: Rendered Layout", "Probe the row layout", "rendered_rows_layout", null);
editor.setStatus("Rendered rows plugin loaded");
"#;

/// A harness on a project with the probe plugin (and `extra` bundled
/// plugins), the file `name` written with `content` and opened.
fn setup(name: &str, content: &str, extra: &[&str]) -> (tempfile::TempDir, EditorTestHarness) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    for plugin in extra {
        copy_plugin(&plugins_dir, plugin);
    }
    fs::write(plugins_dir.join("rendered_rows_probe.ts"), PLUGIN).unwrap();
    let file: PathBuf = project_root.join(name);
    fs::write(&file, content).unwrap();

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
    (temp_dir, harness)
}

/// Run a built-in palette command the way `split_view.rs` does (type the
/// query, Enter) and wait until the screen shows `done`.
fn run_builtin(harness: &mut EditorTestHarness, query: &str, done: &str) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text(query).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(done))
        .unwrap();
}

/// Run a palette command and wait until the status shows `done`.
fn run(harness: &mut EditorTestHarness, command: &str, description: &str, done: &str) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text(command).unwrap();
    let description = description.to_lowercase();
    harness
        .wait_until(|h| h.screen_to_string().to_lowercase().contains(&description))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(done))
        .unwrap();
}

/// The status message that starts with `prefix` (up to the gap before the
/// next status bar item).
fn status(harness: &EditorTestHarness, prefix: &str) -> String {
    let screen = harness.screen_to_string();
    let line = screen
        .lines()
        .find(|l| l.contains(prefix))
        .unwrap_or_else(|| panic!("no `{prefix}` on screen:\n{screen}"));
    let at = line.find(prefix).unwrap();
    let message = &line[at..];
    message[..message.find("  ").unwrap_or(message.len())].to_string()
}

#[test]
fn get_rendered_rows_returns_the_wrapped_rows_as_drawn() {
    let (_dir, mut harness) = setup("long.txt", &format!("{LONG_LINE}\nshort\n"), &[]);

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
    // The gutter as drawn: everything up to and including the separator.
    let gutter = lines[first].find("│ ").unwrap();
    let gutter_width = lines[first][..gutter + "│ ".len()].chars().count();

    // Run it from the palette: the request is sent while the palette is
    // still painted over the pane, and must be answered without it.
    run(
        &mut harness,
        "Test: Rendered Rows",
        "Probe getRenderedRows",
        "RR g=",
    );
    let expected = format!(
        "RR g={gutter_width} full=true h=true pal=false r0=[{row0}] r1=[{row1}] sb1={row1_byte}"
    );
    assert_eq!(status(&harness, "RR g="), expected);
}

#[test]
fn get_rendered_rows_answers_a_named_split_and_not_a_hidden_one() {
    let (_dir, mut harness) = setup("two.txt", "left and right\n", &[]);

    run_builtin(&mut harness, "split vert", "Split pane vertically");
    run(
        &mut harness,
        "Test: Rendered Others",
        "Probe other splits",
        "RO n=",
    );
    assert_eq!(
        status(&harness, "RO n="),
        "RO n=1 shown:true",
        "the other, visible split is answered by its id"
    );

    // Maximize the active split: the other one is no longer on screen, though
    // its view still holds the rectangle it last drew.
    run_builtin(&mut harness, "togmax", "Maximized split");
    run(
        &mut harness,
        "Test: Rendered Others",
        "Probe other splits",
        "RO n=",
    );
    assert_eq!(
        status(&harness, "RO n="),
        "RO n=1 null",
        "a split hidden behind a maximized one is not on screen"
    );
}

#[test]
fn get_rendered_rows_reports_where_the_gutter_is_in_compose_mode() {
    let (_dir, mut harness) = setup(
        "page.md",
        "# Title\n\nalpha bravo charlie\n",
        &["markdown_compose"],
    );

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Markdown: Rendered View").unwrap();
    harness
        .wait_for_screen_contains("Markdown: Rendered View")
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
    // A page narrower than the pane, so it is centred with a margin.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Set Compose Width").unwrap();
    harness
        .wait_for_screen_contains("Set Compose Width")
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("60").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
    // Compose hides the line-number separator once it is on.
    harness
        .wait_until_stable(|h| {
            let s = h.screen_to_string();
            s.lines()
                .any(|l| l.contains("alpha bravo") && !l.contains('│'))
        })
        .unwrap();

    // Where the text is on screen: the pane starts at the left edge.
    let screen = harness.screen_to_string();
    let line = screen
        .lines()
        .find(|l| l.contains("alpha bravo"))
        .expect("the paragraph is on screen");
    let at = line[..line.find("alpha bravo").unwrap()].chars().count();
    assert!(
        at > 10,
        "the page should be centred, with a margin:\n{screen}"
    );

    run(
        &mut harness,
        "Test: Rendered Layout",
        "Probe the row layout",
        "RL gs=",
    );
    let report = status(&harness, "RL gs=");
    assert!(
        report.ends_with(&format!("pad=true at={at} t=[alpha bravo]")),
        "the text should start where it is on screen, after the margin and gutter: {report}"
    );
    assert!(
        !report.starts_with("RL gs=0 "),
        "in compose mode the gutter is not at the left edge: {report}"
    );
}

#[test]
fn get_rendered_rows_is_not_confused_by_an_embed_of_the_same_window() {
    let body: String = (0..30).map(|i| format!("line {i}\n")).collect();
    let (_dir, mut harness) = setup("lines.txt", &body, &[]);

    run(
        &mut harness,
        "Test: Rendered Size",
        "Probe the active split",
        "RS ",
    );
    let before = status(&harness, "RS ");
    assert!(
        before.contains("r0=[line 0"),
        "the split as drawn: {before}"
    );

    // A window embed is painted after the frame's own panes and lays the same
    // leaves out again, at the embed's (smaller) rectangle.
    run(
        &mut harness,
        "Test: Rendered Embed",
        "Probe under a self embed",
        "RE ",
    );
    let after = status(&harness, "RE ");
    assert_eq!(
        after.trim_start_matches("RE "),
        before.trim_start_matches("RS "),
        "the split is still drawn where it was; the embed is a copy elsewhere"
    );
}

#[test]
fn get_rendered_rows_answers_the_focused_buffer_group_panel() {
    let (_dir, mut harness) = setup("plain.txt", "file text\n", &[]);

    run(
        &mut harness,
        "Test: Rendered Group",
        "Probe a buffer group",
        "RG ",
    );
    let report = status(&harness, "RG ");
    assert!(
        report == "RG left" || report == "RG right",
        "the active split is a panel of the focused group, drawn as text: {report}"
    );
}
