//! Started with `--config <file>`, the editor reads only that file, so saves
//! to the User layer must go back to it (#3851). They used to go to
//! `<config_dir>/config.json`, which nothing reads under `--config`, so the
//! change applied live and was gone on the next start.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use std::fs;
use std::path::PathBuf;

/// An editor set up as `main` sets one up for `fresh --config <file>`: the
/// config comes from `<file>` alone and the directory context names it.
/// Returns the harness, the `--config` file and the default user config path.
fn editor_with_config_file(
    contents: &str,
) -> (EditorTestHarness, PathBuf, PathBuf, tempfile::TempDir) {
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    fs::create_dir_all(&project).unwrap();
    let dotfiles = temp.path().join("dotfiles");
    fs::create_dir_all(&dotfiles).unwrap();
    let config_file = dotfiles.join("config.json");
    fs::write(&config_file, contents).unwrap();

    let dir_context = DirectoryContext::for_testing(temp.path()).with_config_file(&config_file);
    let default_user_config = temp.path().join("config").join("config.json");
    assert_eq!(dir_context.config_path(), config_file);

    let config = Config::load_from_file(&config_file).unwrap();
    let harness =
        EditorTestHarness::with_shared_dir_context(100, 40, config, project, dir_context).unwrap();
    (harness, config_file, default_user_config, temp)
}

fn read_json(path: &std::path::Path) -> serde_json::Value {
    serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap()
}

#[test]
fn settings_ui_saves_to_the_config_file() {
    let (mut harness, config_file, default_user_config, _temp) =
        editor_with_config_file("{\n  \"theme\": \"dark\",\n  \"editor\": {\"tab_size\": 7}\n}\n");
    harness.render().unwrap();

    harness.open_settings().unwrap();
    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::NONE)
        .unwrap();
    harness.type_text("tab_size").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap(); // jump to field
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap(); // edit
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("3").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap(); // commit
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let saved = read_json(&config_file);
    assert_eq!(saved["editor"]["tab_size"], 3, "{saved}");
    assert_eq!(
        saved["theme"], "dark",
        "the rest of the file is kept: {saved}"
    );
    assert!(
        !default_user_config.exists(),
        "nothing reads the default user config under --config, so nothing is written there"
    );
    // The live config is re-read from the same file, as the next start reads it.
    assert_eq!(harness.editor().config().editor.tab_size, 3);
    assert_eq!(
        Config::load_from_file(&config_file)
            .unwrap()
            .editor
            .tab_size,
        3
    );
}

#[test]
fn select_keybinding_map_saves_to_the_config_file() {
    let (mut harness, config_file, default_user_config, _temp) =
        editor_with_config_file(r#"{"theme": "dark"}"#);
    harness.render().unwrap();

    harness
        .run_palette_command("Select Keybinding Map")
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("emacs").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    let saved = read_json(&config_file);
    assert_eq!(saved["active_keybinding_map"], "emacs", "{saved}");
    assert_eq!(saved["theme"], "dark", "{saved}");
    assert!(!default_user_config.exists());
}
