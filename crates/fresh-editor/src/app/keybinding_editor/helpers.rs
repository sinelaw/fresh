//! Helper/utility functions for the keybinding editor.

use crate::config::KeyPress;
use crate::input::keybindings::{format_keybinding, KeyContext, KeybindingResolver};
use crossterm::event::{KeyCode, KeyModifiers};

/// The canonical spelling of a `when` clause.
///
/// `KeyContext::from_when_clause` accepts aliases — `file_explorer` and
/// `fileExplorer` are the same context, and the built-in keymaps use both — so
/// anything that groups or matches rows by their context string has to fold
/// them together first. An unrecognised clause (a plugin `mode:` context, or a
/// typo) is passed through unchanged so it still round-trips.
pub fn canonical_context(when: &str) -> String {
    KeyContext::from_when_clause(when)
        .map(|ctx| ctx.to_when_clause())
        .unwrap_or_else(|| when.to_string())
}

/// Format chord keys for display
pub fn format_chord_keys(keys: &[KeyPress]) -> String {
    keys.iter()
        .filter_map(|kp| {
            let key_code = KeybindingResolver::parse_key_public(&kp.key)?;
            let modifiers = KeybindingResolver::parse_modifiers_public(&kp.modifiers);
            Some(format_keybinding(&key_code, &modifiers))
        })
        .collect::<Vec<_>>()
        .join(" ")
}

/// Convert a KeyCode back to a config-friendly name
pub fn key_code_to_config_name(key_code: KeyCode) -> String {
    match key_code {
        KeyCode::Char(c) => c.to_lowercase().to_string(),
        KeyCode::Enter => "Enter".to_string(),
        KeyCode::Tab => "Tab".to_string(),
        KeyCode::Backspace => "Backspace".to_string(),
        KeyCode::Delete => "Delete".to_string(),
        KeyCode::Esc => "Escape".to_string(),
        KeyCode::Up => "Up".to_string(),
        KeyCode::Down => "Down".to_string(),
        KeyCode::Left => "Left".to_string(),
        KeyCode::Right => "Right".to_string(),
        KeyCode::Home => "Home".to_string(),
        KeyCode::End => "End".to_string(),
        KeyCode::PageUp => "PageUp".to_string(),
        KeyCode::PageDown => "PageDown".to_string(),
        KeyCode::Insert => "Insert".to_string(),
        // The one keypad key with no main-keyboard equivalent, so the one the
        // Debug spelling (`KeypadBegin`) would strand: `parse_key` knows it by
        // its keysym name, from the same table the input parser decodes it
        // with. Every other name above is in `keybindings::NAMED_KEYS`, and
        // `config_names_round_trip` is what keeps that true.
        KeyCode::KeypadBegin => "kp_begin".to_string(),
        KeyCode::F(n) => format!("F{}", n),
        // Media and standalone-modifier keys, from the same table the input
        // parser decodes them with. Without this they fell to the `{:?}`
        // spelling below — `"Media(MuteVolume)"` — which `parse_key` then
        // refused, dropping the binding at load: issue #1128, one family
        // over.
        KeyCode::Media(_) | KeyCode::Modifier(_) => {
            fresh_input_parser::media_modifier::keysym_for_code(key_code)
                .map(str::to_string)
                .unwrap_or_else(|| format!("{:?}", key_code))
        }
        _ => format!("{:?}", key_code),
    }
}

/// Convert KeyModifiers back to config-friendly modifier names
pub fn modifiers_to_config_names(modifiers: KeyModifiers) -> Vec<String> {
    let mut names = Vec::new();
    if modifiers.contains(KeyModifiers::CONTROL) {
        names.push("ctrl".to_string());
    }
    if modifiers.contains(KeyModifiers::ALT) {
        names.push("alt".to_string());
    }
    if modifiers.contains(KeyModifiers::SHIFT) {
        names.push("shift".to_string());
    }
    if modifiers.contains(KeyModifiers::SUPER) {
        names.push("super".to_string());
    }
    names
}

/// The config entry the keybinding editor writes for a binding of `key`
/// (its code and modifiers), or else of the chord `chord_keys`, to
/// `action_text` (qualified, e.g. `menu_open:File`: split into the bare
/// action and its args so it parses back to the right variant) in
/// `context`. The web client's keybinding editor writes the same
/// (`keymap.bind`).
pub fn custom_binding(
    key: Option<(KeyCode, KeyModifiers)>,
    chord_keys: Vec<KeyPress>,
    action_text: &str,
    context: &str,
) -> crate::config::Keybinding {
    let (key_name, modifier_names, keys) = match key {
        Some((code, modifiers)) => (
            key_code_to_config_name(code),
            modifiers_to_config_names(modifiers),
            Vec::new(),
        ),
        None => (String::new(), Vec::new(), chord_keys),
    };
    let (action, args) = crate::input::keybindings::Action::unqualify_action(action_text);
    crate::config::Keybinding {
        key: key_name,
        modifiers: modifier_names,
        keys,
        chord: String::new(),
        action,
        args,
        when: Some(context.to_string()),
    }
}

/// The keybinding editor's save, on the configuration's `keybindings`:
/// each of `removes` dropped (matched by action, key, chord and context),
/// then `adds` appended.
pub fn apply_keybinding_changes(
    keybindings: &mut Vec<crate::config::Keybinding>,
    removes: &[crate::config::Keybinding],
    adds: Vec<crate::config::Keybinding>,
) {
    for remove in removes {
        keybindings.retain(|kb| {
            !(kb.action == remove.action
                && kb.key == remove.key
                && kb.modifiers == remove.modifiers
                // Chords carry an empty key/modifiers pair, so without
                // this every custom chord for the same action+context
                // would match and be dropped together.
                && kb.keys == remove.keys
                && kb.when == remove.when)
        });
    }
    keybindings.extend(adds);
}
