//! A separate string registry for plugin-supplied translations, keyed by
//! plugin name so a plugin's strings can be added and removed with it.

use once_cell::sync::Lazy;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::RwLock;

/// locale -> key -> translated string
type Tables = HashMap<String, HashMap<String, String>>;

struct PluginStrings {
    tables: Tables,
    /// The `.i18n.json` the tables were read from, when they were: then
    /// only the locales in use are kept, and another is read back from it
    /// the first time it is asked for (the locale changed).
    source: Option<PathBuf>,
    /// Locales whose table, or its absence, is known: never read again.
    known: HashSet<String>,
    /// Which registration this is: a table read for an earlier one (the
    /// plugin was reloaded meanwhile) is not stored.
    generation: u64,
}

static GENERATION: AtomicU64 = AtomicU64::new(0);

fn next_generation() -> u64 {
    GENERATION.fetch_add(1, Ordering::Relaxed)
}

static PLUGIN_STRINGS: Lazy<RwLock<HashMap<String, PluginStrings>>> =
    Lazy::new(|| RwLock::new(HashMap::new()));

/// Register a plugin's strings, in the form `{ "en": { "key": "value" }, .. }`.
pub fn register_plugin_strings(plugin_name: &str, strings: Tables) {
    let known = strings.keys().cloned().collect();
    insert(
        plugin_name,
        PluginStrings {
            tables: strings,
            source: None,
            known,
            generation: next_generation(),
        },
    );
}

/// Register a plugin's strings as read from `source`, its `.i18n.json`.
/// Only the active locale and the fallback are kept (a plugin ships a dozen
/// languages; across all plugins that is megabytes); after a locale change,
/// the new locale's strings are read again from `source` when first used.
pub fn register_plugin_strings_from(plugin_name: &str, mut strings: Tables, source: &Path) {
    // `strings_in_locale` consults exactly the active locale, then the
    // fallback: those two are all that is kept.
    let known: HashSet<String> =
        [crate::locale(), crate::store::FALLBACK_LOCALE.to_string()].into();
    strings.retain(|locale, _| known.contains(locale));
    strings.shrink_to_fit();
    insert(
        plugin_name,
        PluginStrings {
            tables: strings,
            source: Some(source.to_path_buf()),
            known,
            generation: next_generation(),
        },
    );
}

fn insert(plugin_name: &str, strings: PluginStrings) {
    PLUGIN_STRINGS
        .write()
        .unwrap()
        .insert(plugin_name.to_string(), strings);
}

/// Make sure `locale`'s table of `plugin_name` is loaded, when its strings
/// came from a file that has it.
fn ensure_locale(plugin_name: &str, locale: &str) {
    let (source, generation) = {
        let all = PLUGIN_STRINGS.read().unwrap();
        match all.get(plugin_name) {
            Some(p) if !p.known.contains(locale) => match &p.source {
                Some(source) => (source.clone(), p.generation),
                None => return,
            },
            _ => return,
        }
    };
    let table = std::fs::read_to_string(&source)
        .ok()
        .and_then(|json| serde_json::from_str::<Tables>(&json).ok())
        .and_then(|mut all| all.remove(locale));
    let mut all = PLUGIN_STRINGS.write().unwrap();
    // Re-registered meanwhile (a reload): leave the new strings alone.
    if let Some(p) = all
        .get_mut(plugin_name)
        .filter(|p| p.generation == generation)
    {
        p.known.insert(locale.to_string());
        if let Some(table) = table {
            p.tables.insert(locale.to_string(), table);
        }
    }
}

/// Translate one of a plugin's strings in the active locale, falling back to
/// the fallback locale and then to `key` itself.
pub fn translate_plugin_string(
    plugin_name: &str,
    key: &str,
    args: &HashMap<String, String>,
) -> String {
    let locale = crate::locale();
    ensure_locale(plugin_name, &locale);
    let all_strings = PLUGIN_STRINGS.read().unwrap();

    let Some(plugin_map) = all_strings.get(plugin_name) else {
        return key.to_string();
    };
    let Some(template) = strings_in_locale(&plugin_map.tables, &locale).and_then(|m| m.get(key))
    else {
        return key.to_string();
    };

    let args: Vec<(&str, String)> = args.iter().map(|(k, v)| (k.as_str(), v.clone())).collect();
    crate::interpolate(template, &args)
}

/// Of a plugin's strings (`{ "en": { "key": "value" }, .. }`), those it
/// is translated with in `locale`: that locale's, else the fallback
/// locale's. Each is a template whose `%{name}` parts take the arguments.
pub fn strings_in_locale<'a>(
    strings: &'a HashMap<String, HashMap<String, String>>,
    locale: &str,
) -> Option<&'a HashMap<String, String>> {
    strings
        .get(locale)
        .or_else(|| strings.get(crate::store::FALLBACK_LOCALE))
}

/// Forget a plugin's strings.
pub fn unregister_plugin_strings(plugin_name: &str) {
    PLUGIN_STRINGS.write().unwrap().remove(plugin_name);
}
