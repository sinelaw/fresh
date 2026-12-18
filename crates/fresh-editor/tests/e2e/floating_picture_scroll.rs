//! A picture that takes focus in a floating panel's `Scroll` window: Tab
//! stops on it, a bar beside it marks it focused, and the keys scroll the
//! window over it — what the export dialog's page preview is read with.
//!
//! On the rendered screen only: the picture's handle names no picture (its
//! rows stay blank), and a line under it shows whether the window has been
//! scrolled down to it.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh_core::api::{PluginCommand, WidgetSpec};

const BELOW: &str = "ZZUnderThePictureZZ";

fn spec() -> WidgetSpec {
    serde_json::from_value(serde_json::json!({
        "kind": "col", "children": [
            {"kind": "button", "label": "First", "key": "first"},
            {"kind": "scroll", "key": "window", "children": [
                {"kind": "image", "handle": 0, "rows": 40, "key": "page", "focusable": true},
                {"kind": "label", "text": BELOW}
            ]}
        ]
    }))
    .unwrap()
}

fn mount(harness: &mut EditorTestHarness) {
    let editor = harness.editor_mut();
    editor
        .handle_plugin_command(PluginCommand::MountFloatingWidget {
            plugin: "test-plugin".to_string(),
            panel_id: 1,
            spec: spec(),
            width_pct: 60,
            height_pct: 50,
            as_dock: false,
            focus_marker: true,
            label_align: Default::default(),
            title: Some("Pictures".to_string()),
            closable: true,
            start_blurred: false,
            mode: None,
        })
        .unwrap();
    // The window takes the panel's rows, as the export dialog's does.
    editor
        .handle_plugin_command(PluginCommand::FloatingPanelControl {
            plugin: "test-plugin".to_string(),
            panel_id: 1,
            op: "fill".to_string(),
            arg: 1.0,
        })
        .unwrap();
}

/// Rows with a run of the accent bar's colour down the panel: cells whose
/// ground is the theme's key-hint accent, in one column.
fn bar_rows(harness: &EditorTestHarness) -> usize {
    let accent = harness.editor().theme().help_key_fg;
    let buf = harness.buffer();
    let area = buf.area;
    (0..area.width)
        .map(|x| {
            (0..area.height)
                .filter(|&y| buf[(x, y)].bg == accent)
                .count()
        })
        .max()
        .unwrap_or(0)
}

#[test]
fn a_focused_picture_scrolls_its_window_by_keys() {
    fresh::i18n::set_locale("en");
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    harness.tick_and_render().unwrap();
    mount(&mut harness);
    harness.tick_and_render().unwrap();
    harness.assert_screen_not_contains(BELOW);
    assert!(bar_rows(&harness) < 3, "no bar before it is focused");

    // Tab from the button: focused, a bar runs down its side.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        bar_rows(&harness) > 5,
        "a bar marks the focused picture:\n{}",
        harness.screen_to_string()
    );

    // End: the window's foot, and the line under the picture.
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();
    harness.tick_and_render().unwrap();
    harness.assert_screen_contains(BELOW);

    // Home: back to the top.
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();
    harness.tick_and_render().unwrap();
    harness.assert_screen_not_contains(BELOW);

    // Page Down, twice, reaches it too; the arrows move a row at a time.
    for _ in 0..3 {
        harness
            .send_key(KeyCode::PageDown, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
    }
    harness.tick_and_render().unwrap();
    harness.assert_screen_contains(BELOW);
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        bar_rows(&harness) > 0,
        "the arrow scrolled, focus stayed on the picture"
    );
}
