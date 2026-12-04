//! The editor's themes, served to the client: the built-in themes the
//! editor's core embeds at build time, resolved by its own loader (so a
//! theme's inherited and defaulted keys arrive filled in), and the themes
//! skins bring (`skin/<id>`, `src/skins.rs`; a user skin's only from the
//! workspace's host). The client maps each theme's
//! keys onto its CSS variables.

use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::root::Root;
use crate::workspace_server::host::skins;
use anyhow::Result;
use fresh_editor_core::theme::{Theme, ThemeFile, ThemeLoader, ThemeRegistry};
use serde_json::{json, Value};
use std::sync::OnceLock;

/// The editor's themes: the built-in ones and the user's own (their themes
/// folder), loaded as the editor loads them.
fn registry() -> &'static ThemeRegistry {
    static REGISTRY: OnceLock<ThemeRegistry> = OnceLock::new();
    REGISTRY.get_or_init(|| match crate::config_io::DirectoryContext::from_system() {
        Ok(dirs) => ThemeLoader::new(dirs.themes_dir()).load_all(&[]),
        Err(_) => ThemeLoader::embedded_only().load_all(&[]),
    })
}

/// The themes a setting can name, as the editor's settings screen offers
/// them: each one's display name and the value it is stored as.
pub fn settings_theme_options() -> Vec<(String, String)> {
    registry().settings_theme_options()
}

/// `theme.list`: every theme's key and display name, in the editor's order,
/// then the skins' themes.
pub fn list(ws: Option<&Root>) -> Value {
    let mut themes: Vec<Value> = registry()
        .list()
        .iter()
        .map(|t| json!({ "key": t.key, "name": t.display_name() }))
        .collect();
    for (key, name) in skins::themes(ws) {
        themes.push(json!({ "key": key, "name": format!("{name} (skin)") }));
    }
    json!({ "themes": themes })
}

/// `theme.get`: one theme, fully resolved, in the theme file format.
pub fn get(ws: Option<&Root>, key: &str) -> Result<Value> {
    Ok(hex_colors(serde_json::to_value(ThemeFile::from(
        resolved(ws, key)?,
    ))?))
}

/// One theme, as the editor's loader resolves it: a built-in or user theme
/// by its key, or a skin's (`skin/<id>`).
pub fn resolved(ws: Option<&Root>, key: &str) -> Result<Theme> {
    if key.starts_with(skins::THEME_PREFIX) {
        return skins::theme(ws, key);
    }
    registry()
        .get_cloned(key)
        .ok_or_else(|| err(Code::NotFound, format!("no theme {key}")))
}

/// The theme file with every `[r, g, b]` colour as `"#rrggbb"`, so a colour
/// reaches the client in one of two forms: a string (a hex colour, a
/// colour's name, or "Default") or `{color, …}` holding one.
fn hex_colors(v: Value) -> Value {
    match v {
        Value::Array(a) => match rgb(&a) {
            Some([r, g, b]) => Value::String(format!("#{r:02x}{g:02x}{b:02x}")),
            None => Value::Array(a.into_iter().map(hex_colors).collect()),
        },
        Value::Object(o) => Value::Object(o.into_iter().map(|(k, x)| (k, hex_colors(x))).collect()),
        v => v,
    }
}

/// Three numbers 0–255: a colour.
fn rgb(a: &[Value]) -> Option<[u8; 3]> {
    let [r, g, b] = a else { return None };
    let c = |x: &Value| x.as_u64().and_then(|n| u8::try_from(n).ok());
    Some([c(r)?, c(g)?, c(b)?])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn colours_arrive_as_strings() {
        let v = hex_colors(
            json!({"editor": {"bg": [16, 32, 255], "fg": "White", "sel": {"color": [0, 0, 1]}}, "list": [1, 2]}),
        );
        assert_eq!(
            v,
            json!({"editor": {"bg": "#1020ff", "fg": "White", "sel": {"color": "#000001"}}, "list": [1, 2]})
        );
    }
}
