//! A mouse click must not wait for the plugin thread (#3922).
//!
//! Clicking into the terminal window sends a focus-in event and then the
//! click. `git_explorer` answered the focus-in with a synchronous walk of the
//! workspace, and the click asked the plugin thread — through a blocking
//! round-trip — whether anything listened for `mouse_click`. The question
//! queued behind the walk, so on a large tree or a slow filesystem the editor
//! froze for as long as the walk ran.
//!
//! The probe plugin here stands in for any plugin that keeps its thread busy:
//! its `focus_gained` handler does not return until the test lets it go.

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
use fresh::config::Config;
use std::fs;

/// The plugin is let go after this long even if the test never does it, so a
/// regression fails the test instead of hanging it.
const WATCHDOG: std::time::Duration = std::time::Duration::from_secs(30);

fn probe_plugin(release: &std::path::Path) -> String {
    format!(
        r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
const release = {release:?};

// A listener, so a click has a hook to dispatch.
editor.on("mouse_click", () => {{}});

// Hold the plugin thread the way a long synchronous directory walk did.
editor.on("focus_gained", () => {{
  while (!editor.fileExists(release)) {{}}
}});

editor.setStatus("busy probe loaded");
"#,
        release = release.to_string_lossy()
    )
}

#[test]
fn mouse_click_does_not_wait_for_a_busy_plugin() {
    let dir = tempfile::TempDir::new().unwrap();
    let root = dir.path().canonicalize().unwrap();
    let file = root.join("notes.txt");
    fs::write(&file, "hello world\n").unwrap();
    let release = root.join("release-plugin");

    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    let plugin_path = plugins_dir.join("busy_probe.ts");
    fs::write(&plugin_path, probe_plugin(&release)).unwrap();

    let mut config = Config::default();
    config.plugins.insert(
        "busy_probe".to_string(),
        fresh_core::config::PluginConfig {
            enabled: true,
            path: Some(plugin_path),
            ..Default::default()
        },
    );
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(100, 30, config, root.clone()).unwrap();
    harness
        .wait_for_screen_contains("busy probe loaded")
        .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    let (col, row) = harness
        .find_text_on_screen("world")
        .expect("the file's text is on screen");

    {
        let release = release.clone();
        std::thread::spawn(move || {
            std::thread::sleep(WATCHDOG);
            let _ = fs::write(release, "");
        });
    }

    // The focus-in occupies the plugin thread; the click comes right after.
    // Both go straight to the editor so nothing in the harness waits on the
    // plugin in between.
    harness.editor_mut().focus_gained();
    for kind in [
        MouseEventKind::Down(MouseButton::Left),
        MouseEventKind::Up(MouseButton::Left),
    ] {
        harness
            .send_mouse_reporting_render(MouseEvent {
                kind,
                column: col,
                row,
                modifiers: KeyModifiers::empty(),
            })
            .unwrap();
    }
    let plugin_was_released_first = release.exists();
    fs::write(&release, "").unwrap();

    assert!(
        !plugin_was_released_first,
        "the click waited for the busy plugin thread instead of being handled"
    );
    assert_eq!(
        harness.cursor_position(),
        "hello ".len(),
        "the click should have moved the cursor to `world`"
    );
}
