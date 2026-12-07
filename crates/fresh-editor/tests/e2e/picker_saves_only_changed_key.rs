//! The palette pickers (Select Keybinding Map, Select Cursor Style, Select
//! Locale) persist the one setting they change, as Select Theme and the
//! toggles do. They used to save the whole in-memory config through
//! `save_to_layer`, so everything that lives only in memory — plugin
//! defaults, `setSetting` values, the status-bar layout — was copied into the
//! user's `config.json` on the first pick.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use std::fs;
use std::path::PathBuf;

/// An editor whose in-memory config holds a value no file has (`tab_size`
/// 7, standing in for plugin defaults and `setSetting` values), with the
/// user's `config.json` holding `existing` (or absent when `None`).
fn editor_with_memory_only_setting(
    existing: Option<&str>,
) -> (EditorTestHarness, PathBuf, tempfile::TempDir) {
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    fs::create_dir_all(&project).unwrap();
    let dir_context = DirectoryContext::for_testing(temp.path());
    let config_path = dir_context.config_path();
    if let Some(existing) = existing {
        fs::create_dir_all(config_path.parent().unwrap()).unwrap();
        fs::write(&config_path, existing).unwrap();
    }

    let mut config = Config::default();
    config.editor.tab_size = 7;
    let harness = EditorTestHarness::create(
        100,
        40,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(project)
            .with_shared_dir_context(dir_context)
            .without_empty_plugins_dir(),
    )
    .unwrap();
    (harness, config_path, temp)
}

fn read_json(path: &std::path::Path) -> serde_json::Value {
    serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap()
}

/// The keys of the saved file, `version` aside (every write stamps it).
fn saved_keys(saved: &serde_json::Value) -> Vec<String> {
    let mut keys: Vec<String> = saved
        .as_object()
        .unwrap()
        .keys()
        .filter(|k| *k != "version")
        .cloned()
        .collect();
    keys.sort();
    keys
}

fn pick(harness: &mut EditorTestHarness, command: &str, choice: &str) {
    harness.render().unwrap();
    harness.run_palette_command(command).unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text(choice).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
}

#[test]
fn select_keybinding_map_writes_only_the_keybinding_map() {
    let (mut harness, config_path, _temp) = editor_with_memory_only_setting(None);
    pick(&mut harness, "Select Keybinding Map", "emacs");

    let saved = read_json(&config_path);
    assert_eq!(saved["active_keybinding_map"], "emacs", "{saved}");
    assert_eq!(saved_keys(&saved), ["active_keybinding_map"], "{saved}");
}

#[test]
fn select_keybinding_map_keeps_the_users_other_settings() {
    let (mut harness, config_path, _temp) = editor_with_memory_only_setting(Some(
        "{\n  \"theme\": \"light\",\n  \"editor\": {\"line_wrap\": true}\n}\n",
    ));
    pick(&mut harness, "Select Keybinding Map", "emacs");

    let saved = read_json(&config_path);
    assert_eq!(saved["active_keybinding_map"], "emacs", "{saved}");
    assert_eq!(saved["theme"], "light", "{saved}");
    assert_eq!(saved["editor"], serde_json::json!({"line_wrap": true}));
    assert_eq!(
        saved_keys(&saved),
        ["active_keybinding_map", "editor", "theme"],
        "{saved}"
    );
}

#[test]
fn select_cursor_style_writes_only_the_cursor_style() {
    let (mut harness, config_path, _temp) = editor_with_memory_only_setting(None);
    pick(&mut harness, "Select Cursor Style", "steady_bar");

    let saved = read_json(&config_path);
    assert_eq!(
        saved,
        serde_json::json!({"version": saved["version"], "editor": {"cursor_style": "steady_bar"}}),
    );
}

/// Picks English, the locale the tests already run in: the locale is
/// process-wide, so switching it here would change other tests' strings.
#[test]
fn select_locale_writes_only_the_locale() {
    let (mut harness, config_path, _temp) = editor_with_memory_only_setting(None);
    pick(&mut harness, "Select Locale", "en");

    let saved = read_json(&config_path);
    assert_eq!(saved["locale"], "en", "{saved}");
    assert_eq!(saved_keys(&saved), ["locale"], "{saved}");
}
