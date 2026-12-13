//! The `mouse_click` hook reports the button and every modifier held (#3932).
//!
//! It used to report `modifiers` as `"shift"` or `""` — a Ctrl or Alt click
//! arrived as a plain one — and it fired for left clicks only, although its
//! payload documents `"left"`, `"right"` and `"middle"`. The probe plugin
//! here shows each click it hears in the status bar, so the test reads what
//! the plugin was told off the screen.

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
use fresh::config::Config;
use fresh::model::filesystem::Canonical;
use std::fs;

const PROBE: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
let clicks = 0;
editor.on("mouse_click", (data) => {
  clicks += 1;
  editor.setStatus(`heard#${clicks} ${data.button} [${data.modifiers}] row=${data.buffer_row}`);
});
editor.setStatus("click probe loaded");
"#;

fn setup() -> (EditorTestHarness, tempfile::TempDir) {
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path().canonical().unwrap();
    let file = root.join("notes.txt");
    fs::write(&file, "first line\nsecond line\nthird line\n").unwrap();

    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    let plugin_path = plugins_dir.join("click_probe.ts");
    fs::write(&plugin_path, PROBE).unwrap();

    let mut config = Config::default();
    config.plugins.insert(
        "click_probe".to_string(),
        fresh_core::config::PluginConfig {
            enabled: true,
            path: Some(plugin_path),
            ..Default::default()
        },
    );
    let mut h = EditorTestHarness::with_config_and_working_dir(100, 30, config, root).unwrap();
    h.wait_for_screen_contains("click probe loaded").unwrap();
    h.open_file(&file).unwrap();
    h.render().unwrap();
    (h, dir)
}

/// Press and release `button` with `modifiers` held on `second`'s line.
fn click(h: &mut EditorTestHarness, button: MouseButton, modifiers: KeyModifiers) {
    let (col, row) = h
        .find_text_on_screen("second")
        .expect("the file's text is on screen");
    for kind in [MouseEventKind::Down(button), MouseEventKind::Up(button)] {
        h.send_mouse(MouseEvent {
            kind,
            column: col + 2,
            row,
            modifiers,
        })
        .unwrap();
    }
    h.render().unwrap();
}

#[test]
fn mouse_click_hook_reports_every_modifier() {
    let (mut h, _dir) = setup();

    click(&mut h, MouseButton::Left, KeyModifiers::NONE);
    h.wait_for_screen_contains("heard#1 left [] row=1").unwrap();

    click(&mut h, MouseButton::Left, KeyModifiers::CONTROL);
    h.wait_for_screen_contains("heard#2 left [ctrl] row=1")
        .unwrap();

    click(&mut h, MouseButton::Left, KeyModifiers::SHIFT);
    h.wait_for_screen_contains("heard#3 left [shift] row=1")
        .unwrap();

    click(&mut h, MouseButton::Left, KeyModifiers::ALT);
    h.wait_for_screen_contains("heard#4 left [alt] row=1")
        .unwrap();

    click(
        &mut h,
        MouseButton::Left,
        KeyModifiers::CONTROL | KeyModifiers::SHIFT,
    );
    h.wait_for_screen_contains("heard#5 left [ctrl+shift] row=1")
        .unwrap();
}

#[test]
fn mouse_click_hook_hears_right_and_middle_clicks() {
    let (mut h, _dir) = setup();

    click(&mut h, MouseButton::Right, KeyModifiers::NONE);
    h.wait_for_screen_contains("heard#1 right [] row=1")
        .unwrap();

    click(&mut h, MouseButton::Middle, KeyModifiers::NONE);
    h.wait_for_screen_contains("heard#2 middle [] row=1")
        .unwrap();

    click(&mut h, MouseButton::Middle, KeyModifiers::ALT);
    h.wait_for_screen_contains("heard#3 middle [alt] row=1")
        .unwrap();
}

/// Ctrl+Right-Click is a click like any other: the hook hears it (#3932).
///
/// The theme inspector used to take this one before the pane's content leaf
/// could report it — a capture-phase handler on the whole frame that stopped
/// the press. The inspector is a command now (`show_theme_info_at_cursor`),
/// so nothing intercepts the gesture and the modifier reaches the plugin.
#[test]
fn mouse_click_hook_hears_ctrl_right_click() {
    let (mut h, _dir) = setup();

    click(&mut h, MouseButton::Right, KeyModifiers::CONTROL);
    h.wait_for_screen_contains("heard#1 right [ctrl] row=1")
        .unwrap();

    click(
        &mut h,
        MouseButton::Right,
        KeyModifiers::CONTROL | KeyModifiers::SHIFT,
    );
    h.wait_for_screen_contains("heard#2 right [ctrl+shift] row=1")
        .unwrap();
}
