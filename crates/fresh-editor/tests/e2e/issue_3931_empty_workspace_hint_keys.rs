//! Issue #3931: the hint on the empty workspace pane named the default keys
//! even after the user had rebound or unbound them.

use crate::common::harness::EditorTestHarness;
use fresh::config::{Config, Keybinding};
use fresh::input::keybindings::Action;

fn bind(key: &str, mods: &[&str], action: &str, when: &str) -> Keybinding {
    serde_json::from_value(serde_json::json!({
        "key": key, "modifiers": mods, "action": action, "when": when
    }))
    .unwrap()
}

/// One buffer, closed, with the auto-created replacement and the explorer
/// both suppressed so the placeholder pane survives.
fn empty_workspace(keymap: &str, keybindings: Vec<Keybinding>) -> EditorTestHarness {
    let mut config = Config {
        active_keybinding_map: keymap.into(),
        keybindings,
        ..Config::default()
    };
    config.editor.auto_create_empty_buffer_on_last_buffer_close = false;
    config.file_explorer.auto_open_on_last_buffer_close = false;
    config.auto_attach = false;

    let mut harness = EditorTestHarness::with_config(120, 32, config).unwrap();
    harness.load_buffer_from_text("line one\nline two").unwrap();
    harness
        .editor_mut()
        .dispatch_action_for_tests(Action::CloseTab);
    harness.render().unwrap();
    let buffer = harness.editor().active_buffer();
    assert!(
        harness
            .editor()
            .active_window()
            .buffer_metadata
            .get(&buffer)
            .is_some_and(|m| m.synthetic_placeholder),
        "setup: expected the empty-workspace placeholder"
    );
    harness
}

#[test]
fn hint_shows_default_keys_for_default_keymap() {
    let harness = empty_workspace("default", Vec::new());
    harness.assert_screen_contains(
        "Ctrl+P  command palette   ·   Ctrl+O  open file   ·   Ctrl+E  file explorer",
    );
}

/// The configuration from the issue: VS Code-style palette/explorer keys and
/// Ctrl+E unbound.
#[test]
fn hint_follows_custom_keybindings() {
    let harness = empty_workspace(
        "vscode",
        vec![
            bind("p", &["ctrl"], "quick_open_files", "global"),
            bind("p", &["ctrl", "shift"], "command_palette", "global"),
            bind("e", &["ctrl", "shift"], "focus_file_explorer", "normal"),
            bind("e", &["ctrl"], "unbind", "normal"),
        ],
    );
    harness.assert_screen_contains(
        "Ctrl+Shift+P  command palette   ·   Ctrl+O  open file   ·   Ctrl+Shift+E  file explorer",
    );
}
