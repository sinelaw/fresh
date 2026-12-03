//! The editor's keymap and settings, served to clients, so a client (the
//! web client) acts on the keys the editor does and shares its settings
//! file rather than keeping its own.
//!
//! - `keymap.get`: the keys of the active keymap (`active_keybinding_map`:
//!   default, emacs, vscode, …) with the user's own bindings over them, as
//!   the editor's [`KeybindingResolver`] resolves them in a buffer.
//! - `settings.get`: the settings a client has an equivalent of, by name
//!   ([`SETTINGS`]), as the editor's configuration holds them.
//! - `settings.set`: one of those written to the user's config file through
//!   the editor's own writer ([`ConfigResolver::save_setting_to_layer`]), so
//!   the terminal editor reads the same choice.
//!
//! Only the settings in [`SETTINGS`] can be written: the configuration also
//! names programs to run (language servers, formatters), which a client
//! must not be able to change.

use crate::config::Config;
use crate::config_io::{ConfigLayer, ConfigResolver, DirectoryContext};
use crate::input::keybindings::{Key, KeyContext, KeybindingResolver};
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use crossterm::event::{KeyCode, KeyModifiers};
use serde_json::Value;
use std::path::Path;

/// The settings a client has an equivalent of: each one's name and where
/// it is in the editor's configuration (a JSON pointer), as its value is
/// written there.
pub const SETTINGS: &[(&str, &str)] = &[
    ("keymap", "/active_keybinding_map"),
    ("theme", "/theme"),
    ("auto_close", "/editor/auto_close"),
    ("auto_save", "/editor/auto_save_enabled"),
    ("auto_save_seconds", "/editor/auto_save_interval_secs"),
    ("highlight_current_line", "/editor/highlight_current_line"),
    ("highlight_occurrences", "/editor/highlight_occurrences"),
    ("highlight_brackets", "/editor/highlight_matching_brackets"),
    ("rainbow_brackets", "/editor/rainbow_brackets"),
    ("indentation_guide", "/editor/indentation_guide"),
    ("inlay_hints", "/editor/enable_inlay_hints"),
    ("rulers", "/editor/rulers"),
    ("page_width", "/editor/page_width"),
    ("preview_tabs", "/file_explorer/preview_tabs"),
];

/// A key in the editor's compact syntax as [`Key`] prints it (`C-S-left`,
/// `f12`, `space`), except that a printable character is itself rather than
/// its name (`C-/`, not `C-slash`), which the syntax reads as well.
fn key_text(code: KeyCode, mods: KeyModifiers) -> String {
    let key = Key::new(code, mods);
    let full = key.to_string();
    match key.code() {
        KeyCode::Char(c) if c != ' ' => {
            let name = Key::plain(key.code()).to_string();
            let prefix = full.strip_suffix(name.as_str()).unwrap_or("");
            format!("{prefix}{}", c.to_lowercase())
        }
        _ => full,
    }
}

/// `keymap.get`: the keys that do something in a buffer, each with the
/// editor's action (its name and arguments) and the keys in the editor's
/// compact syntax (`C-x C-s`, `M-S-<`, `f12`).
pub fn keymap(config: &Config) -> msg::Keymap {
    let resolver = KeybindingResolver::new(config);
    let mut seen = std::collections::HashSet::new();
    let bindings = resolver
        .effective_bindings(KeyContext::Normal)
        .into_iter()
        .filter_map(|(seq, action)| {
            let keys: Vec<String> = seq.into_iter().map(|(c, m)| key_text(c, m)).collect();
            let keys = keys.join(" ");
            // `S-Tab` and `BackTab` are bound apart and are one key.
            if !seen.insert(keys.clone()) {
                return None;
            }
            let spec = action.to_action_spec();
            Some(msg::KeyBinding {
                keys,
                action: spec.action,
                args: spec.args.into_iter().collect(),
            })
        })
        .collect();
    let mut labels: std::collections::BTreeMap<_, std::collections::BTreeMap<_, _>> =
        Default::default();
    for (action, context, label) in resolver.action_labels() {
        labels.entry(action).or_default().insert(context, label);
    }
    msg::Keymap {
        keymap: config.active_keybinding_map.to_string(),
        bindings,
        labels,
    }
}

/// `keys.parse`: each key read as the editor reads a binding's keys
/// ([`crate::input::keybindings::parse_key_seq`]) and written as `keymap`
/// writes them; `None` for one it cannot read. A single key's label is the
/// one the editor gives a mode's binding for `getKeybindingLabel`.
pub fn parse_keys(keys: &[String]) -> msg::ParsedKeys {
    let seqs: Vec<_> = keys
        .iter()
        .map(|k| crate::input::keybindings::parse_key_seq(k))
        .collect();
    msg::ParsedKeys {
        keys: seqs
            .iter()
            .map(|seq| {
                seq.as_ref().map(|seq| {
                    let keys: Vec<String> = seq
                        .keys()
                        .iter()
                        .map(|key| key_text(key.code(), key.mods()))
                        .collect();
                    keys.join(" ")
                })
            })
            .collect(),
        labels: seqs
            .iter()
            .map(|seq| {
                let key = seq.as_ref()?.single()?;
                Some(crate::input::keybindings::format_keybinding(
                    &key.code(),
                    &key.mods(),
                ))
            })
            .collect(),
    }
}

/// The keymaps `keymap` can be set to: the built-in ones, then the user's.
fn keymaps(config: &Config) -> Vec<String> {
    let mut names: Vec<String> = crate::config::KeybindingMapName::BUILTIN_OPTIONS
        .iter()
        .map(|s| s.to_string())
        .collect();
    let mut own: Vec<&String> = config.keybinding_maps.keys().collect();
    own.sort();
    for name in own {
        if !names.contains(name) {
            names.push(name.clone());
        }
    }
    names
}

/// `settings.get`: each of [`SETTINGS`], as the configuration holds it.
pub fn settings(config: &Config) -> Result<msg::Settings> {
    let tree = serde_json::to_value(config)?;
    let settings = SETTINGS
        .iter()
        .map(|(name, pointer)| {
            let value = tree.pointer(pointer).cloned().unwrap_or(Value::Null);
            (name.to_string(), value)
        })
        .collect();
    Ok(msg::Settings {
        settings,
        keymaps: keymaps(config),
    })
}

/// `settings.set`: setting `name` to `value` in the user's config file (as
/// the editor's settings do: a value equal to the default is removed from
/// the file), `config` being what the editor resolves for the workspace at
/// `root` now.
pub fn set(
    dirs: DirectoryContext,
    root: &Path,
    config: &Config,
    name: &str,
    value: Value,
) -> Result<()> {
    let Some((_, pointer)) = SETTINGS.iter().find(|(n, _)| *n == name) else {
        return Err(err(Code::BadRequest, format!("no setting {name}")));
    };
    if name == "keymap" {
        let known = value
            .as_str()
            .is_some_and(|k| keymaps(config).iter().any(|n| n == k));
        if !known {
            return Err(err(Code::BadRequest, format!("no keymap {value}")));
        }
    }
    let mut tree = serde_json::to_value(config)?;
    match tree.pointer_mut(pointer) {
        Some(slot) => *slot = value,
        None => return Err(err(Code::BadRequest, format!("no setting {name}"))),
    }
    let changed: Config =
        serde_json::from_value(tree).map_err(|e| err(Code::BadRequest, format!("{name}: {e}")))?;
    ConfigResolver::new(dirs, root.to_path_buf())
        .save_setting_to_layer(&changed, pointer, ConfigLayer::User)
        .map_err(|e| err(Code::Failed, format!("cannot save {name}: {e}")))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bound<'a>(km: &'a msg::Keymap, keys: &str) -> Option<&'a msg::KeyBinding> {
        km.bindings.iter().find(|b| b.keys == keys)
    }

    #[test]
    fn the_default_keymap_is_the_editors() {
        let km = keymap(&Config::default());
        assert_eq!(km.keymap, "default");
        // Ctrl+W selects a word, Ctrl+P is Quick Open, Ctrl+O opens a file.
        assert_eq!(bound(&km, "C-w").unwrap().action, "select_word");
        assert_eq!(bound(&km, "C-p").unwrap().action, "quick_open");
        assert_eq!(bound(&km, "C-o").unwrap().action, "open");
        let file = bound(&km, "M-f").unwrap();
        assert_eq!(file.action, "menu_open");
        assert_eq!(file.args["name"], "File");
        // The terminal aliases are not keys a client reads.
        assert!(bound(&km, "C-/").is_some());
        assert!(bound(&km, "C-7").is_none());
        // Single keys first, fewer modifiers first: Ctrl+' before Ctrl+O
        // (same modifiers, by key), both before a chord.
        let i = |k: &str| km.bindings.iter().position(|b| b.keys == k).unwrap();
        assert!(i("left") < i("C-'"));
        assert!(i("C-'") < i("C-o"));
        assert_eq!(
            bound(&km, "escape").unwrap().action,
            "remove_secondary_cursors"
        );
        assert_eq!(bound(&km, "C-space").unwrap().action, "lsp_completion");
    }

    #[test]
    fn keys_read_back_as_the_editor_wrote_them() {
        let k = |s: &str| {
            let key = crate::input::keybindings::parse_key_press(s).unwrap();
            key_text(key.code(), key.mods())
        };
        assert_eq!(k("C-slash"), "C-/");
        assert_eq!(k("M-S-<"), "M-S-<");
        assert_eq!(k("C-S-Left"), "C-S-left");
        assert_eq!(k("S-Tab"), "backtab");
        assert_eq!(k("F12"), "f12");
        assert_eq!(k("C--"), "C--");
    }

    #[test]
    fn emacs_has_its_chords_and_its_overrides() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let km = keymap(&config);
        assert_eq!(bound(&km, "C-x C-s").unwrap().action, "save");
        assert_eq!(bound(&km, "C-p").unwrap().action, "move_up");
        assert_eq!(bound(&km, "M-x").unwrap().action, "quick_open");
        // Ctrl+X begins chords: it is not a key of its own.
        assert!(bound(&km, "C-x").is_none());
        // Alt+G begins goto-line's chords: the Go menu's key is gone.
        assert!(bound(&km, "M-g").is_none());
        assert_eq!(bound(&km, "M-g g").unwrap().action, "goto_line");
        // Alt+F is a word right there, not the File menu.
        assert_eq!(bound(&km, "M-f").unwrap().action, "move_word_end");
    }

    #[test]
    fn the_users_bindings_win() {
        let config = Config {
            keybindings: serde_json::from_value(serde_json::json!([
                {"key": "w", "modifiers": ["ctrl"], "action": "close_tab"},
                {"key": "o", "modifiers": ["ctrl"], "action": "noop"},
            ]))
            .unwrap(),
            ..Config::default()
        };
        let km = keymap(&config);
        assert_eq!(bound(&km, "C-w").unwrap().action, "close_tab");
        assert!(bound(&km, "C-o").is_none());
    }

    #[test]
    fn a_setting_is_written_to_the_users_file() {
        let tmp = tempfile::tempdir().unwrap();
        let dirs = DirectoryContext::for_testing(tmp.path());
        let root = tmp.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let load = || Config::load_with_layers(&dirs, &root);

        let s = settings(&load()).unwrap();
        assert_eq!(s.settings["keymap"], "default");
        assert_eq!(s.settings["auto_save"], false);
        assert!(s.keymaps.iter().any(|k| k == "emacs"));

        set(dirs.clone(), &root, &load(), "keymap", "emacs".into()).unwrap();
        set(
            dirs.clone(),
            &root,
            &load(),
            "rulers",
            serde_json::json!([80, 100]),
        )
        .unwrap();
        let s = settings(&load()).unwrap();
        assert_eq!(s.settings["keymap"], "emacs");
        assert_eq!(s.settings["rulers"], serde_json::json!([80, 100]));
        let file = std::fs::read_to_string(dirs.config_path()).unwrap();
        assert!(file.contains("emacs"), "{file}");
        assert_eq!(keymap(&load()).keymap, "emacs");

        // Back to the default: the key leaves the file.
        set(dirs.clone(), &root, &load(), "keymap", "default".into()).unwrap();
        let file = std::fs::read_to_string(dirs.config_path()).unwrap();
        assert!(!file.contains("active_keybinding_map"), "{file}");

        // Only the client's settings, with values of their type, and only
        // known keymaps.
        let refused = |name: &str, value: Value| {
            let e = set(dirs.clone(), &root, &load(), name, value).unwrap_err();
            assert_eq!(
                crate::workspace_server::host::error::code_of(&e),
                Code::BadRequest
            );
        };
        refused("lsp", serde_json::json!({}));
        refused("auto_save", "yes".into());
        refused("keymap", "nonesuch".into());
    }
}
