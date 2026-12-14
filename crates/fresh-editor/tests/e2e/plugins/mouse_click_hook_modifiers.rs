//! The `mouse_click` hook reports the button and every modifier held (#3932).
//!
//! It used to report `modifiers` as `"shift"` or `""` — a Ctrl or Alt click
//! arrived as a plain one — and it fired for left clicks only, although its
//! payload documents `"left"`, `"right"` and `"middle"`. The probe plugin
//! here shows each click it hears in the status bar, so the test reads what
//! the plugin was told off the screen.

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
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
    setup_with(Vec::new())
}

/// The same, with `"action": "unbind"` on Ctrl+Right-Click — the one config
/// line that hands the chord to plugins (#3932).
fn setup_unbound() -> (EditorTestHarness, tempfile::TempDir) {
    setup_with(vec![fresh::config::Keybinding {
        key: "RightClick".to_string(),
        modifiers: vec!["ctrl".to_string()],
        keys: Vec::new(),
        chord: String::new(),
        action: "unbind".to_string(),
        args: Default::default(),
        when: Some("global".to_string()),
    }])
}

fn setup_with(
    keybindings: Vec<fresh::config::Keybinding>,
) -> (EditorTestHarness, tempfile::TempDir) {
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
    config.keybindings = keybindings;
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

/// **Ctrl+Right-Click belongs to the theme inspector until it is unbound.**
///
/// That is the point of the gesture being a keymap entry rather than a
/// listener hardcoded in the view (#3932): what the chord does is a config
/// decision. The default keymap binds it to `show_theme_info_at_pointer`,
/// which claims the press the way any bound key does — so the plugin does
/// *not* hear that one, and hears every chord beside it.
#[test]
fn ctrl_right_click_is_the_inspectors_binding_by_default() {
    let (mut h, _dir) = setup();

    click(&mut h, MouseButton::Right, KeyModifiers::CONTROL);
    h.wait_for_screen_contains("Theme Info").unwrap();
    h.assert_screen_not_contains("right [ctrl]");

    // Ctrl+Shift+Right is bound to nothing, so it still reaches the hook.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    click(
        &mut h,
        MouseButton::Right,
        KeyModifiers::CONTROL | KeyModifiers::SHIFT,
    );
    h.wait_for_screen_contains("heard#1 right [ctrl+shift] row=1")
        .unwrap();
}

/// And unbinding it hands the click to plugins — the reporter's case.
#[test]
fn unbinding_ctrl_right_click_gives_the_click_to_plugins() {
    let (mut h, _dir) = setup_unbound();

    click(&mut h, MouseButton::Right, KeyModifiers::CONTROL);
    h.wait_for_screen_contains("heard#1 right [ctrl] row=1")
        .unwrap();
    h.assert_screen_not_contains("Theme Info");
}
