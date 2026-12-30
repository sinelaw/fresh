//! Runtime configuration I/O operations.
//!
//! This module contains system directory detection and config loading utilities
//! that require runtime dependencies (dirs, tracing).
//! These are separated from config.rs to allow schema-only builds.

use crate::config::{Config, ConfigError, DefaultTrustLevel};
use crate::model::filesystem::Canonical;
use crate::partial_config::{Merge, PartialConfig};
use serde_json::Value;
#[cfg(any(target_os = "macos", test))]
use std::ffi::OsStr;
use std::path::{Path, PathBuf};

// ============================================================================
// JSON Utilities
// ============================================================================

/// Recursively strip null values and empty objects from a JSON value.
/// This ensures that config layer files only contain the actual overridden values,
/// not null placeholders for inherited fields.
fn strip_nulls(value: Value) -> Option<Value> {
    match value {
        Value::Null => None,
        Value::Object(map) => {
            let filtered: serde_json::Map<String, Value> = map
                .into_iter()
                .filter_map(|(k, v)| strip_nulls(v).map(|v| (k, v)))
                .collect();
            if filtered.is_empty() {
                None
            } else {
                Some(Value::Object(filtered))
            }
        }
        Value::Array(arr) => {
            let filtered: Vec<Value> = arr.into_iter().filter_map(strip_nulls).collect();
            Some(Value::Array(filtered))
        }
        other => Some(other),
    }
}

/// Recursively strip default values (empty strings, empty arrays) from a JSON
/// value — but only where the on-disk file doesn't already have a value at the
/// same path. This keeps redundant serde defaults out of freshly written
/// config while never deleting an empty the user wrote by hand: an empty
/// collection in the file is a *meaningful* override whenever the built-in
/// default is non-empty (e.g. `"status_bar": {"left": []}` emptying the
/// status bar), and every writer here funnels the user's own document back
/// through this function, so an unconditional strip turns any unrelated
/// settings write into silent data loss on those keys.
///
/// `existing` is the parsed value at the same path in the file being
/// rewritten (`None` when the path is new).
fn strip_empty_defaults(value: Value, existing: Option<&Value>) -> Option<Value> {
    match value {
        Value::Null => None,
        Value::String(s) if s.is_empty() => existing.map(|_| Value::String(s)),
        Value::Array(arr) if arr.is_empty() => existing.map(|_| Value::Array(arr)),
        Value::Object(map) => {
            let filtered: serde_json::Map<String, Value> = map
                .into_iter()
                .filter_map(|(k, v)| {
                    let sub_existing = existing.and_then(|e| e.get(&k));
                    // An empty `args` array is meaningful even when newly
                    // written: it means "launch this LSP server with no
                    // arguments", as opposed to an omitted `args` which
                    // inherits the default server's arguments (e.g.
                    // marksman's `server`). Stripping it would make it
                    // impossible to replace a default server that takes args
                    // with one that takes none (#2549), so keep it.
                    if k == "args" && matches!(&v, Value::Array(a) if a.is_empty()) {
                        return Some((k, v));
                    }
                    // A language's `edit_rules` are kept exactly: `[]` turns
                    // its rules off, and an empty template (`"replace_before":
                    // ""`) means something other than a missing one. The
                    // Settings UI writes a whole language entry on any change,
                    // so stripping would break the rules on an unrelated save.
                    if k == "edit_rules" {
                        return Some((k, v));
                    }
                    strip_empty_defaults(v, sub_existing).map(|v| (k, v))
                })
                .collect();
            if filtered.is_empty() && existing.is_none() {
                None
            } else {
                Some(Value::Object(filtered))
            }
        }
        Value::Array(arr) => {
            let filtered: Vec<Value> = arr
                .into_iter()
                .enumerate()
                .filter_map(|(i, v)| strip_empty_defaults(v, existing.and_then(|e| e.get(i))))
                .collect();
            if filtered.is_empty() && existing.is_none() {
                None
            } else {
                Some(Value::Array(filtered))
            }
        }
        other => Some(other),
    }
}

/// Takes each `plugins.<name>.settings` object out of `config`, with the
/// plugin's name.
fn take_plugin_settings(config: &mut Value) -> Vec<(String, Value)> {
    let Some(plugins) = config.get_mut("plugins").and_then(Value::as_object_mut) else {
        return Vec::new();
    };
    plugins
        .iter_mut()
        .filter_map(|(name, plugin)| {
            let settings = plugin.as_object_mut()?.remove("settings")?;
            Some((name.clone(), settings))
        })
        .collect()
}

/// Puts back what [`take_plugin_settings`] took, making `plugins.<name>`
/// again where the strip removed it as empty.
fn restore_plugin_settings(config: &mut Value, settings: Vec<(String, Value)>) {
    for (name, value) in settings {
        let Some(root) = config.as_object_mut() else {
            return;
        };
        let plugins = root
            .entry("plugins")
            .or_insert_with(|| Value::Object(Default::default()));
        if let Some(plugins) = plugins.as_object_mut() {
            let plugin = plugins
                .entry(name)
                .or_insert_with(|| Value::Object(Default::default()));
            if let Some(plugin) = plugin.as_object_mut() {
                plugin.insert("settings".to_string(), value);
            }
        }
    }
}

/// Set a value at a JSON pointer path, creating intermediate objects as needed.
/// The pointer should be in JSON Pointer format (e.g., "/editor/tab_size").
pub(crate) fn set_json_pointer(root: &mut Value, pointer: &str, value: Value) {
    if pointer.is_empty() || pointer == "/" {
        *root = value;
        return;
    }

    let parts: Vec<&str> = pointer.trim_start_matches('/').split('/').collect();

    let mut current = root;
    for (i, part) in parts.iter().enumerate() {
        if i == parts.len() - 1 {
            // Last part - set the value
            if let Value::Object(map) = current {
                map.insert(part.to_string(), value);
            }
            return;
        }

        // Intermediate part - ensure it exists as an object
        if let Value::Object(map) = current {
            if !map.contains_key(*part) {
                map.insert(part.to_string(), Value::Object(Default::default()));
            }
            current = map.get_mut(*part).unwrap();
        } else {
            return; // Can't traverse non-object
        }
    }
}

/// Remove a value at a JSON pointer path.
pub fn remove_json_pointer(root: &mut Value, pointer: &str) {
    if pointer.is_empty() || pointer == "/" {
        return;
    }

    let parts: Vec<&str> = pointer.trim_start_matches('/').split('/').collect();

    let mut current = root;
    for (i, part) in parts.iter().enumerate() {
        if i == parts.len() - 1 {
            // Last part - remove the key
            if let Value::Object(map) = current {
                map.remove(*part);
            }
            return;
        }

        // Intermediate part - traverse
        if let Value::Object(map) = current {
            if let Some(next) = map.get_mut(*part) {
                current = next;
            } else {
                return; // Path doesn't exist
            }
        } else {
            return; // Can't traverse non-object
        }
    }
}

/// Strip defaults/nulls from `value`, ensure the parent directory exists, and
/// write to `path`.
///
/// When `path` already holds a JSON object, the new values are applied onto the
/// existing file *text* through the JSONC CST so the user's comments,
/// formatting, and untouched inline annotations survive the write. Only when
/// there is no usable existing file (new file, unparseable, or a non-object
/// root) do we fall back to pretty-printing from scratch.
/// Held across each read-merge-write of a config layer's file
/// ([`ConfigResolver::save_to_layer`], [`ConfigResolver::save_changes_to_layer`]):
/// a process writing from more than one thread (the workspace server, for
/// its clients) would otherwise lose one of two writes made together, or
/// rename away the other's temp file.
static LAYER_WRITES: std::sync::Mutex<()> = std::sync::Mutex::new(());

fn write_clean_value_to_path(path: &Path, value: Value) -> Result<(), ConfigError> {
    if let Some(parent_dir) = path.parent() {
        std::fs::create_dir_all(parent_dir)
            .map_err(|e| ConfigError::IoError(format!("{}: {}", parent_dir.display(), e)))?;
    }
    // What the file holds right now, for two purposes: empties already present
    // in it survive the strip (see `strip_empty_defaults`), and the reconcile
    // preserves its comments. Unparseable content degrades to `None` — the
    // callers that refuse to clobber an unparseable file have already errored
    // before reaching here.
    let existing = std::fs::read_to_string(path)
        .ok()
        .and_then(|text| crate::config::parse_config_jsonc(&text).ok());
    let mut stripped = strip_nulls(value).unwrap_or(Value::Object(Default::default()));
    // Plugins' settings are kept as they are: they hold no serde defaults to
    // strip, only what a plugin's user set, where an empty list differs from
    // a non-empty default (a language with no renderer tools is shown as
    // code) and stripping it would lose the change on save.
    let plugin_settings = take_plugin_settings(&mut stripped);
    let mut clean = strip_empty_defaults(stripped, existing.as_ref())
        .unwrap_or(Value::Object(Default::default()));
    restore_plugin_settings(&mut clean, plugin_settings);

    let output = render_config_text(path, &clean)?;
    // Write via a sibling temp file + rename so a crash mid-write can't leave
    // a truncated config (a truncated file silently loads as defaults on the
    // next launch) — same discipline as the workspace save.
    let tmp = path.with_extension("json.tmp");
    std::fs::write(&tmp, output)
        .map_err(|e| ConfigError::IoError(format!("{}: {}", tmp.display(), e)))?;
    std::fs::rename(&tmp, path)
        .map_err(|e| ConfigError::IoError(format!("{}: {}", path.display(), e)))?;
    Ok(())
}

/// Produce the on-disk text for `clean`, preserving comments from any existing
/// file at `path` when possible (see `write_clean_value_to_path`).
fn render_config_text(path: &Path, clean: &Value) -> Result<String, ConfigError> {
    if let (Value::Object(_), Ok(existing)) = (clean, std::fs::read_to_string(path)) {
        if let Some(text) = reconcile_preserving_comments(&existing, clean) {
            return Ok(text);
        }
    }
    serde_json::to_string_pretty(clean).map_err(|e| ConfigError::SerializeError(e.to_string()))
}

/// Apply `clean` (a JSON object) onto the existing JSONC `existing` text via the
/// CST, returning the edited text. Returns `None` when `existing` can't be
/// parsed or its root isn't an object, so the caller can fall back to a fresh
/// pretty-print.
fn reconcile_preserving_comments(existing: &str, clean: &Value) -> Option<String> {
    use jsonc_parser::cst::CstRootNode;

    let Value::Object(target) = clean else {
        return None;
    };
    let root = CstRootNode::parse(existing, &Default::default()).ok()?;
    // Bail out (pretty-print fresh) if the document root isn't a JSON object —
    // editing a scalar/array root in place isn't meaningful for our configs.
    root.value()?.as_object()?;
    let obj = root.object_value_or_set();
    reconcile_cst_object(&obj, target);
    Some(root.to_string())
}

/// Recursively reconcile a CST object node so it matches `target`, touching as
/// little as possible: unchanged properties are left exactly as written (commas,
/// whitespace, and inline comments intact), nested objects recurse, removed keys
/// are deleted, and new keys are appended.
fn reconcile_cst_object(
    obj: &jsonc_parser::cst::CstObject,
    target: &serde_json::Map<String, Value>,
) {
    use jsonc_parser::cst::CstObjectProp;

    let prop_name = |prop: &CstObjectProp| -> Option<String> {
        prop.name().and_then(|n| n.decoded_value().ok())
    };

    // Remove properties that are no longer present in the target.
    for prop in obj.properties() {
        match prop_name(&prop) {
            Some(name) if target.contains_key(&name) => {}
            _ => prop.remove(),
        }
    }

    // Insert or update properties from the target.
    for (key, new_value) in target {
        match obj.get(key) {
            Some(prop) => {
                // Skip writes when the value is already equal so existing
                // formatting/comments on that value are preserved verbatim.
                let current = prop.value().and_then(|n| n.to_serde_value());
                if current.as_ref() == Some(new_value) {
                    continue;
                }
                match (new_value, prop.value().and_then(|n| n.as_object())) {
                    // Both sides are objects: recurse to keep inner comments.
                    (Value::Object(child_target), Some(child_obj)) => {
                        reconcile_cst_object(&child_obj, child_target);
                    }
                    // Otherwise replace the value wholesale.
                    _ => prop.set_value(json_value_to_cst_input(new_value)),
                }
            }
            None => {
                obj.append(key, json_value_to_cst_input(new_value));
            }
        }
    }
}

/// Convert a `serde_json::Value` into the CST's input-value representation used
/// for inserts and replacements.
fn json_value_to_cst_input(value: &Value) -> jsonc_parser::cst::CstInputValue {
    use jsonc_parser::cst::CstInputValue;
    match value {
        Value::Null => CstInputValue::Null,
        Value::Bool(b) => CstInputValue::Bool(*b),
        Value::Number(n) => CstInputValue::Number(n.to_string()),
        Value::String(s) => CstInputValue::String(s.clone()),
        Value::Array(arr) => {
            CstInputValue::Array(arr.iter().map(json_value_to_cst_input).collect())
        }
        Value::Object(map) => CstInputValue::Object(
            map.iter()
                .map(|(k, v)| (k.clone(), json_value_to_cst_input(v)))
                .collect(),
        ),
    }
}

/// Read an existing config file as raw JSON, returning an empty object when the file
/// is absent or empty.
///
/// **Errors** (rather than returning an empty object) when the file exists with
/// content that can't be parsed. This is used on the read-modify-write save
/// path: silently treating an unparseable file as empty would make the
/// subsequent write overwrite the user's entire config with just the new
/// edits. Failing here instead leaves the file untouched and lets the caller
/// surface the parse error.
fn read_existing_json(path: &Path) -> Result<Value, ConfigError> {
    if !path.exists() {
        return Ok(Value::Object(Default::default()));
    }
    let content = std::fs::read_to_string(path)
        .map_err(|e| ConfigError::IoError(format!("{}: {}", path.display(), e)))?;
    if content.trim().is_empty() {
        return Ok(Value::Object(Default::default()));
    }
    crate::config::parse_config_jsonc(&content)
        .map_err(|e| ConfigError::ParseError(format!("{}: {}", path.display(), e)))
}

// ============================================================================
// Configuration Migration System
// ============================================================================

/// Current config schema version.
/// Increment this when making breaking changes to config structure.
pub const CURRENT_CONFIG_VERSION: u32 = 4;

/// Apply all necessary migrations to bring a config JSON to the current version.
pub fn migrate_config(mut value: Value) -> Result<Value, ConfigError> {
    let version = value.get("version").and_then(|v| v.as_u64()).unwrap_or(0) as u32;

    // Apply migrations sequentially
    if version < 1 {
        value = migrate_v0_to_v1(value)?;
    }
    if version < 2 {
        value = migrate_v1_to_v2(value)?;
    }
    if version < 3 {
        value = migrate_v2_to_v3(value)?;
    }
    if version < 4 {
        value = migrate_v3_to_v4(value)?;
    }
    // Whatever the version says: an old name can come back into a current
    // file (pasted from older docs, or written by an older build sharing the
    // dotfiles), and is read under its new name rather than ignored.
    rename_legacy_keys(&mut value);

    Ok(value)
}

/// Migration from v0 (implicit/missing version) to v1.
/// This is the initial migration that establishes the version field.
fn migrate_v0_to_v1(mut value: Value) -> Result<Value, ConfigError> {
    if let Value::Object(ref mut map) = value {
        // Set version to 1
        map.insert("version".to_string(), Value::Number(1.into()));

        // Example: rename camelCase keys to snake_case if they exist
        if let Some(Value::Object(ref mut editor_map)) = map.get_mut("editor") {
            // tabSize -> tab_size (hypothetical legacy format)
            if let Some(val) = editor_map.remove("tabSize") {
                editor_map.entry("tab_size").or_insert(val);
            }
            // lineNumbers -> line_numbers
            if let Some(val) = editor_map.remove("lineNumbers") {
                editor_map.entry("line_numbers").or_insert(val);
            }
        }
    }
    Ok(value)
}

/// Migration from v1 to v2.
///
/// Injects `"{remote}"` at the front of `editor.status_bar.left` when
/// the user has customized the list and the element is not already
/// present. Users who never overrode the default get the element via
/// `default_status_bar_left` at resolve time — we intentionally skip
/// inserting a `status_bar` object here so those users stay on the
/// rolling default if future versions reorder or rename elements.
fn migrate_v1_to_v2(mut value: Value) -> Result<Value, ConfigError> {
    if let Value::Object(ref mut map) = value {
        map.insert("version".to_string(), Value::Number(2.into()));

        let left = map
            .get_mut("editor")
            .and_then(|editor| editor.as_object_mut())
            .and_then(|editor| editor.get_mut("status_bar"))
            .and_then(|status_bar| status_bar.as_object_mut())
            .and_then(|status_bar| status_bar.get_mut("left"))
            .and_then(|left| left.as_array_mut());

        if let Some(left) = left {
            let already_present = left.iter().any(|v| v.as_str() == Some("{remote}"));
            if !already_present {
                left.insert(0, Value::String("{remote}".to_string()));
            }
        }
    }
    Ok(value)
}

/// Migration from v2 to v3: `orchestrator_mode` is now `auto_attach`.
fn migrate_v2_to_v3(mut value: Value) -> Result<Value, ConfigError> {
    if let Value::Object(ref mut map) = value {
        map.insert("version".to_string(), Value::Number(3.into()));
    }
    rename_legacy_keys(&mut value);
    Ok(value)
}

/// Migration from v3 to v4: `languages.<id>.auto_indent` now takes effect.
///
/// Before v4 it was a bool defaulting to `true` that nothing read, and the
/// Settings dialog wrote it into every language entry it saved. Read as
/// written it would now override `editor.auto_indent: false`, so a `true` is
/// dropped (the language follows `editor.auto_indent`, as before); a `false`
/// is left alone.
fn migrate_v3_to_v4(mut value: Value) -> Result<Value, ConfigError> {
    if let Value::Object(ref mut map) = value {
        map.insert("version".to_string(), Value::Number(4.into()));
        if let Some(Value::Object(languages)) = map.get_mut("languages") {
            for language in languages.values_mut() {
                if let Value::Object(language) = language {
                    if language.get("auto_indent") == Some(&Value::Bool(true)) {
                        language.remove("auto_indent");
                    }
                }
            }
        }
    }
    Ok(value)
}

/// Rename the top-level keys a later name replaced, keeping the new key's
/// value when a file has both. Part of the v3 migration, and also applied to
/// a file before it is written back, so a file still on an old name moves to
/// the new one the first time any setting is saved — rather than holding the
/// two side by side.
///
/// Also retires the `markdown_source` plugin's entry, whose list editing is
/// now Markdown's built-in `edit_rules`: a file that disabled the plugin gets
/// `languages.markdown.edit_rules: []` instead, unless it sets those itself.
pub fn rename_legacy_keys(value: &mut Value) {
    const RENAMED: [(&str, &str); 1] = [("orchestrator_mode", "auto_attach")];
    if let Value::Object(map) = value {
        for (old, new) in RENAMED {
            if let Some(v) = map.remove(old) {
                map.entry(new).or_insert(v);
            }
        }
        let markdown_source = map
            .get_mut("plugins")
            .and_then(Value::as_object_mut)
            .and_then(|plugins| plugins.remove("markdown_source"));
        if markdown_source
            .as_ref()
            .and_then(|p| p.get("enabled"))
            .and_then(Value::as_bool)
            == Some(false)
        {
            let markdown = map
                .entry("languages")
                .or_insert_with(|| Value::Object(Default::default()))
                .as_object_mut()
                .map(|languages| {
                    languages
                        .entry("markdown")
                        .or_insert_with(|| Value::Object(Default::default()))
                });
            if let Some(Value::Object(markdown)) = markdown {
                markdown
                    .entry("edit_rules")
                    .or_insert_with(|| Value::Array(Vec::new()));
            }
        }
        if let Some(Value::Object(plugins)) = map.get_mut("plugins") {
            for (plugin, old, new) in RENAMED_PLUGIN_SETTINGS {
                let settings = plugins
                    .get_mut(*plugin)
                    .and_then(|p| p.get_mut("settings"))
                    .and_then(|s| s.as_object_mut());
                if let Some(settings) = settings {
                    if let Some(v) = settings.remove(*old) {
                        settings.entry(*new).or_insert(v);
                    }
                }
            }
        }
    }
}

/// Settings of the bundled plugins that were declared in camelCase, before
/// they moved to the snake_case every other config key uses:
/// `(plugin, old key, new key)` under `plugins.<plugin>.settings`.
///
/// A file still using an old key is read under the new one (every layer
/// goes through [`migrate_config`]), and is rewritten with the new key the
/// first time a setting is saved to it. A file that has both keeps the new
/// one's value.
pub const RENAMED_PLUGIN_SETTINGS: &[(&str, &str, &str)] = &[
    ("dashboard", "autoOpen", "auto_open"),
    ("dashboard", "weatherLocation", "weather_location"),
    ("dashboard", "weatherUnits", "weather_units"),
    ("flash", "labelPool", "label_pool"),
    ("flash", "skipRule", "skip_rule"),
    ("git_explorer", "colorNames", "color_names"),
    ("live_sessions", "claudeCloud", "claude_cloud"),
    ("live_sessions", "claudeCommand", "claude_command"),
    ("live_sessions", "claudeLocal", "claude_local"),
    ("live_sessions", "cloudMaxAgeDays", "cloud_max_age_days"),
    ("live_sessions", "codexCloud", "codex_cloud"),
    ("live_sessions", "codexCommand", "codex_command"),
    ("live_sessions", "codexLocal", "codex_local"),
    ("live_sessions", "pollSeconds", "poll_seconds"),
    ("markdown_toc", "autoOpen", "auto_open"),
    ("markdown_toc", "foldBuffer", "fold_buffer"),
    ("orchestrator", "autoOpenDock", "auto_open_dock"),
    ("orchestrator", "defaultView", "default_view"),
    ("orchestrator", "detectionRulesUrl", "detection_rules_url"),
    ("orchestrator", "notifySound", "notify_sound"),
    ("orchestrator", "showAllWorktrees", "show_all_worktrees"),
    (
        "orchestrator",
        "showEmptyWorkspaces",
        "show_empty_workspaces",
    ),
    ("vi_mode", "arrowKeys", "arrow_keys"),
    ("vi_mode", "autoStart", "auto_start"),
    (
        "vi_mode",
        "searchWordUnderCursor",
        "search_word_under_cursor",
    ),
    ("welcome_screen", "showOnStartup", "show_on_startup"),
    ("workboard", "statusBarBeacon", "status_bar_beacon"),
];

/// Represents a configuration layer in the 4-level hierarchy.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConfigLayer {
    /// Hardcoded defaults embedded in binary (lowest precedence)
    System,
    /// User-global settings (~/.config/fresh/config.json)
    User,
    /// Project-local settings ($PROJECT_ROOT/.fresh/config.json)
    Project,
    /// Runtime/volatile session state (highest precedence)
    Session,
}

impl ConfigLayer {
    /// Get the precedence level (higher = takes priority)
    pub fn precedence(self) -> u8 {
        match self {
            Self::System => 0,
            Self::User => 1,
            Self::Project => 2,
            Self::Session => 3,
        }
    }
}

/// Manages loading and merging of all configuration layers.
///
/// Resolution order: System → User → Project → Session
/// Higher precedence layers override lower precedence layers.
pub struct ConfigResolver {
    dir_context: DirectoryContext,
    working_dir: PathBuf,
}

impl ConfigResolver {
    /// Create a new ConfigResolver for a working directory.
    pub fn new(dir_context: DirectoryContext, working_dir: PathBuf) -> Self {
        Self {
            dir_context,
            working_dir,
        }
    }

    /// Load all layers and merge them into a resolved Config.
    ///
    /// Layers are merged from highest to lowest precedence:
    /// Session > Project > UserPlatform > User > System
    ///
    /// Each layer fills in values missing from higher precedence layers.
    ///
    /// A layer that can't be loaded at all (unreadable, or not valid JSONC) is
    /// skipped with a warning; it never discards the other layers. A layer
    /// with a wrongly typed field loses just that field (see
    /// [`ConfigResolver::load_layer_from_path`]).
    pub fn resolve(&self) -> Result<Config, ConfigError> {
        // Load one layer, skipping it (with a warning) when it can't be read
        // or parsed, so one bad file never resets the others to defaults.
        let lenient = skip_unloadable_layer;

        // Start with highest precedence layer (Session)
        let mut merged = lenient("session", self.load_session_layer()).unwrap_or_default();

        // Merge in Project layer (fills missing values)
        if let Some(project_partial) = lenient("project", self.load_project_layer()) {
            tracing::debug!("Loaded project config layer");
            merged.merge_from(&project_partial);
        }

        // Merge in User Platform layer (e.g., config_linux.json)
        if let Some(platform_partial) = lenient("user platform", self.load_user_platform_layer()) {
            tracing::debug!("Loaded user platform config layer");
            merged.merge_from(&platform_partial);
        }

        // Merge in User layer (fills remaining missing values)
        if let Some(user_partial) = lenient("user", self.load_user_layer()) {
            tracing::debug!("Loaded user config layer");
            merged.merge_from(&user_partial);
        }

        // Resolve to concrete Config (applies system defaults for any remaining None values)
        Ok(merged.resolve())
    }

    /// Get the path to user config file.
    pub fn user_config_path(&self) -> PathBuf {
        self.dir_context.config_path()
    }

    /// Get the path to project config file.
    /// Checks new location first (.fresh/config.json), falls back to legacy (config.json).
    pub fn project_config_path(&self) -> PathBuf {
        let new_path = self.working_dir.join(".fresh").join("config.json");
        if new_path.exists() {
            return new_path;
        }
        // Fall back to legacy location for backward compatibility
        let legacy_path = self.working_dir.join("config.json");
        if legacy_path.exists() {
            return legacy_path;
        }
        // Return new path as default for new projects
        new_path
    }

    /// Get the preferred path for writing project config (new location).
    pub fn project_config_write_path(&self) -> PathBuf {
        self.working_dir.join(".fresh").join("config.json")
    }

    /// Get the path to session config file.
    pub fn session_config_path(&self) -> PathBuf {
        self.working_dir.join(".fresh").join("session.json")
    }

    /// Get the platform-specific config filename.
    fn platform_config_filename() -> Option<&'static str> {
        if cfg!(target_os = "linux") {
            Some("config_linux.json")
        } else if cfg!(target_os = "macos") {
            Some("config_macos.json")
        } else if cfg!(target_os = "windows") {
            Some("config_windows.json")
        } else {
            None
        }
    }

    /// Get the path to platform-specific user config file.
    pub fn user_platform_config_path(&self) -> Option<PathBuf> {
        Self::platform_config_filename().map(|filename| self.dir_context.config_dir.join(filename))
    }

    /// Load the user layer from disk.
    pub fn load_user_layer(&self) -> Result<Option<PartialConfig>, ConfigError> {
        self.load_layer_from_path(&self.user_config_path())
    }

    /// Whether a `--config` file replaces the layered system (see
    /// [`DirectoryContext::config_file`]). It is then the only file read, as
    /// at startup, so the platform, project and session layers load as empty.
    fn explicit_config_file(&self) -> bool {
        self.dir_context.config_file.is_some()
    }

    /// Load the platform-specific user layer from disk.
    pub fn load_user_platform_layer(&self) -> Result<Option<PartialConfig>, ConfigError> {
        if self.explicit_config_file() {
            return Ok(None);
        }
        if let Some(path) = self.user_platform_config_path() {
            self.load_layer_from_path(&path)
        } else {
            Ok(None)
        }
    }

    /// Load the project layer from disk.
    pub fn load_project_layer(&self) -> Result<Option<PartialConfig>, ConfigError> {
        if self.explicit_config_file() {
            return Ok(None);
        }
        self.load_repo_layer(&self.project_config_path())
    }

    /// Load the session layer from disk.
    pub fn load_session_layer(&self) -> Result<Option<PartialConfig>, ConfigError> {
        if self.explicit_config_file() {
            return Ok(None);
        }
        self.load_repo_layer(&self.session_config_path())
    }

    /// Load a layer whose file sits in the project, which may be a stranger's
    /// repository. Never its `workspace_trust` (a repository must not be able
    /// to vouch for itself), and, unless the user trusts the folder, none of
    /// the settings that choose what runs ([`PartialConfig::take_what_runs`]).
    fn load_repo_layer(&self, path: &Path) -> Result<Option<PartialConfig>, ConfigError> {
        let mut layer = self.load_layer_from_path(path)?;
        if let Some(partial) = &mut layer {
            if partial.workspace_trust.take().is_some() {
                tracing::warn!(
                    "{}: ignoring \"workspace_trust\": it is read only from the user config",
                    path.display()
                );
            }
            if !self.folder_is_trusted() {
                let held_back = partial.take_what_runs();
                if !held_back.is_empty() {
                    tracing::info!(
                        "{}: ignoring {} until this folder is trusted",
                        path.display(),
                        held_back.join(", ")
                    );
                }
            }
        }
        Ok(layer)
    }

    /// Whether the user trusts the folder the project's config is in. By the
    /// recorded decision (else their default level), on this machine, where
    /// that file is: with nothing on record, it is not trusted.
    fn folder_is_trusted(&self) -> bool {
        use crate::trust_store::{store_for_workspace, TrustLevel};
        let fs = crate::model::filesystem::StdFileSystem;
        store_for_workspace(&self.dir_context, &fs, &self.working_dir).level()
            == TrustLevel::Trusted
    }

    /// Keep what waits for trust in the project's own config (`layer`) as the
    /// file had it (`before`) when `changed` pointers are written into it.
    /// Such a setting is not in the config being edited, so the language it
    /// is part of comes without it, and writing that would drop it from the
    /// project's file. Changing one itself is refused: it would do nothing.
    fn keep_held_back<'a>(
        &self,
        layer: ConfigLayer,
        before: &Value,
        after: &mut Value,
        mut changed: impl Iterator<Item = &'a String>,
    ) -> Result<(), ConfigError> {
        let of_the_project = matches!(layer, ConfigLayer::Project | ConfigLayer::Session);
        if !of_the_project || self.folder_is_trusted() {
            return Ok(());
        }
        let held_back = |value: &Value| {
            let mut value = value.clone();
            prune_invalid_fields(&mut value);
            serde_json::from_value::<PartialConfig>(value)
                .map(|mut partial| partial.take_what_runs())
                .unwrap_or_default()
        };
        let had = held_back(before);
        let both: Vec<String> = had.iter().cloned().chain(held_back(after)).collect();
        let within = |p: &str| {
            both.iter()
                .any(|h| p == h || p.starts_with(&format!("{h}/")))
        };
        if let Some(pointer) = changed.find(|p| within(p)) {
            return Err(ConfigError::ValidationError(format!(
                "{pointer} decides what runs, so in a project's settings it waits \
                 until you trust the project"
            )));
        }
        for pointer in had {
            if let Some(value) = before.pointer(&pointer) {
                set_json_pointer(after, &pointer, value.clone());
            }
        }
        Ok(())
    }

    /// Whether the project's config sets something that waits for trust: a
    /// change of the folder's trust then changes the resolved config.
    pub fn repo_config_needs_trust(&self) -> bool {
        self.repo_layers()
            .iter_mut()
            .any(|layer| !layer.take_what_runs().is_empty())
    }

    /// The languages whose servers the project's config sets: those a change
    /// of the folder's trust changes, or takes away.
    pub fn repo_lsp_languages(&self) -> Vec<String> {
        self.repo_layers()
            .into_iter()
            .filter_map(|layer| layer.lsp)
            .flat_map(|lsp| lsp.into_keys())
            .collect()
    }

    /// The project's config files as they are, whatever the folder's trust.
    fn repo_layers(&self) -> Vec<PartialConfig> {
        if self.explicit_config_file() {
            return Vec::new();
        }
        [self.session_config_path(), self.project_config_path()]
            .iter()
            .filter_map(|path| self.load_layer_from_path(path).ok().flatten())
            .collect()
    }

    /// The trust level folders without a decision of their own open with,
    /// from the user's own files alone (`--config`'s, when given). Not read
    /// from a resolved [`Config`], which plugins can change at runtime.
    pub fn default_trust_level(dir_context: &DirectoryContext) -> DefaultTrustLevel {
        let resolver = Self::new(dir_context.clone(), PathBuf::new());
        let mut merged =
            skip_unloadable_layer("user platform", resolver.load_user_platform_layer())
                .unwrap_or_default();
        if let Some(user) = skip_unloadable_layer("user", resolver.load_user_layer()) {
            merged.merge_from(&user);
        }
        merged
            .workspace_trust
            .and_then(|t| t.default_level)
            .unwrap_or_default()
    }

    /// Load a layer from a specific path, applying migrations if needed.
    ///
    /// A field whose value has the wrong type (e.g. a string where an object
    /// is expected) is dropped with a warning naming the file and the field,
    /// and the rest of the layer is kept. Only when the offending part can't
    /// be isolated does the whole layer fail to load.
    fn load_layer_from_path(&self, path: &Path) -> Result<Option<PartialConfig>, ConfigError> {
        if !path.exists() {
            return Ok(None);
        }

        let content = std::fs::read_to_string(path)
            .map_err(|e| ConfigError::IoError(format!("{}: {}", path.display(), e)))?;

        // Parse as raw JSONC first (comments/trailing commas tolerated)
        let value: Value = crate::config::parse_config_jsonc(&content)
            .map_err(|e| ConfigError::ParseError(format!("{}: {}", path.display(), e)))?;

        // Apply migrations
        let mut migrated = migrate_config(value)?;

        // Now deserialize to PartialConfig
        let err = match PartialConfig::from_layer_value(migrated.clone()) {
            Ok(partial) => return Ok(Some(partial)),
            Err(e) => e,
        };

        // Drop just the fields that don't deserialize, keeping the rest.
        let removed = prune_invalid_fields(&mut migrated);
        match PartialConfig::from_layer_value(migrated) {
            Ok(partial) if !removed.is_empty() => {
                for (pointer, reason) in &removed {
                    tracing::warn!(
                        "{}: ignoring invalid setting \"{}\": {}",
                        path.display(),
                        pointer,
                        reason
                    );
                }
                Ok(Some(partial))
            }
            _ => Err(ConfigError::ParseError(format!(
                "{}: {}",
                path.display(),
                err
            ))),
        }
    }

    /// Resolve the writable path for `layer`, returning an error for the read-only
    /// System layer.
    fn layer_write_path(&self, layer: ConfigLayer) -> Result<PathBuf, ConfigError> {
        match layer {
            ConfigLayer::User => Ok(self.user_config_path()),
            ConfigLayer::Project => Ok(self.project_config_write_path()),
            ConfigLayer::Session => Ok(self.session_config_path()),
            ConfigLayer::System => Err(ConfigError::ValidationError(
                "Cannot write to System layer".to_string(),
            )),
        }
    }

    /// Save a config to a specific layer, writing only the delta from parent layers.
    pub fn save_to_layer(&self, config: &Config, layer: ConfigLayer) -> Result<(), ConfigError> {
        let _writing = LAYER_WRITES.lock().unwrap_or_else(|e| e.into_inner());
        let path = self.layer_write_path(layer)?;

        let parent_partial = self.resolve_up_to_layer(layer)?;
        let parent = PartialConfig::from(&parent_partial.resolve());
        let current = PartialConfig::from(config);
        let delta = diff_partial_config(&current, &parent);

        // Preserve any manual edits made externally; delta takes precedence.
        // Fail loudly on an unparseable existing file rather than discarding it
        // (which would clobber the user's whole config on write).
        // Brought to the current version first, as it reads on load, so the
        // file is written at that version (see `migrate_config`).
        let original = migrate_config(read_existing_json(&path)?)?;
        // Invalid fields the file already has (the loader ignores them with a
        // warning) don't block the save: the rest of the file is merged, and
        // they are put back afterwards for the user to fix.
        let mut pruned = original.clone();
        let removed = prune_invalid_fields(&mut pruned);
        let existing: PartialConfig = serde_json::from_value(pruned)
            .map_err(|e| ConfigError::ParseError(format!("{}: {}", path.display(), e)))?;
        let existing_value = serde_json::to_value(&existing)
            .map_err(|e| ConfigError::SerializeError(e.to_string()))?;
        let mut merged = delta;
        merged.merge_from(&existing);

        let mut merged_value = serde_json::to_value(&merged)
            .map_err(|e| ConfigError::SerializeError(e.to_string()))?;
        restore_invalid_fields(
            &mut merged_value,
            &original,
            &existing_value,
            &removed,
            &path,
        );
        write_clean_value_to_path(&path, merged_value)
    }

    /// Save specific changes to a layer file using JSON pointer paths.
    ///
    /// This reads the existing file, applies only the specified changes,
    /// and writes back. This preserves any manual edits not touched by the changes.
    pub fn save_changes_to_layer(
        &self,
        changes: &std::collections::HashMap<String, serde_json::Value>,
        deletions: &std::collections::HashSet<String>,
        layer: ConfigLayer,
    ) -> Result<(), ConfigError> {
        let _writing = LAYER_WRITES.lock().unwrap_or_else(|e| e.into_inner());
        let path = self.layer_write_path(layer)?;

        // Brought to the current version first, as it reads on load, so the
        // file is written at that version: a value a migration would drop on
        // the next load (an old file's stale entry) is dropped now, and one
        // the changes write isn't mistaken for it.
        let mut config_value = migrate_config(read_existing_json(&path)?)?;

        // A change that replaces a whole array or object the file had an
        // invalid entry in drops that entry: say so, since the user's file
        // loses something they wrote.
        let mut existing_pruned = config_value.clone();
        for (pointer, _) in prune_invalid_fields(&mut existing_pruned) {
            if let Some(change) = changes
                .keys()
                .find(|c| pointer.starts_with(&format!("{}/", c)))
            {
                tracing::warn!(
                    "{}: dropping invalid setting \"{}\" as \"{}\" is replaced",
                    path.display(),
                    pointer,
                    change
                );
            }
        }

        let before = config_value.clone();
        for pointer in deletions {
            remove_json_pointer(&mut config_value, pointer);
        }
        for (pointer, value) in changes {
            set_json_pointer(&mut config_value, pointer, value.clone());
        }
        let changed = changes.keys().chain(deletions);
        self.keep_held_back(layer, &before, &mut config_value, changed)?;

        // Validate before writing. Invalid fields the file already had (the
        // loader ignores them with a warning) don't block the save and are
        // left in place; only a change that is itself invalid is refused.
        if let Err(e) = serde_json::from_value::<PartialConfig>(config_value.clone()) {
            let mut pruned = config_value.clone();
            let removed = prune_invalid_fields(&mut pruned);
            let overlaps = |a: &str, b: &str| {
                a == b || a.starts_with(&format!("{}/", b)) || b.starts_with(&format!("{}/", a))
            };
            let only_preexisting = !removed.is_empty()
                && removed
                    .iter()
                    .all(|(p, _)| !changes.keys().any(|c| overlaps(p, c)));
            if !only_preexisting || serde_json::from_value::<PartialConfig>(pruned).is_err() {
                return Err(ConfigError::ValidationError(format!(
                    "Result config would be invalid: {}",
                    e
                )));
            }
        }

        write_clean_value_to_path(&path, config_value)
    }

    /// Save one setting of `config` (the JSON pointer `pointer`, e.g.
    /// `/editor/rulers`) to `layer`, leaving the rest of the file untouched.
    ///
    /// When the value equals what the layers below would give, the key is
    /// removed from the file instead, so setting a value back to its
    /// default really takes effect (an omitted key would otherwise leave the
    /// file's old value in place).
    pub fn save_setting_to_layer(
        &self,
        config: &Config,
        pointer: &str,
        layer: ConfigLayer,
    ) -> Result<(), ConfigError> {
        let current =
            serde_json::to_value(config).map_err(|e| ConfigError::SerializeError(e.to_string()))?;
        let value = current
            .pointer(pointer)
            .cloned()
            .ok_or_else(|| ConfigError::ValidationError(format!("Unknown setting: {}", pointer)))?;
        let parent = serde_json::to_value(self.resolve_up_to_layer(layer)?.resolve())
            .map_err(|e| ConfigError::SerializeError(e.to_string()))?;

        let mut changes = std::collections::HashMap::new();
        let mut deletions = std::collections::HashSet::new();
        if parent.pointer(pointer) == Some(&value) {
            deletions.insert(pointer.to_string());
        } else {
            changes.insert(pointer.to_string(), value);
        }
        self.save_changes_to_layer(&changes, &deletions, layer)
    }

    /// Resolve config by merging layers below the target layer.
    /// Used to calculate the "parent" config for delta serialization.
    ///
    /// A layer that can't be loaded is skipped with a warning, as
    /// [`ConfigResolver::resolve`] skips it, so it doesn't block saves to the
    /// layers above it.
    fn resolve_up_to_layer(&self, layer: ConfigLayer) -> Result<PartialConfig, ConfigError> {
        let mut merged = PartialConfig::default();

        // Merge from highest precedence (just below target) to lowest
        // Session layer: parent includes Project + UserPlatform + User
        // Project layer: parent includes UserPlatform + User
        // User layer: parent is empty (system defaults applied during resolve)

        let lenient = skip_unloadable_layer;
        if layer == ConfigLayer::Session {
            // Session's parent is Project + UserPlatform + User
            if let Some(project) = lenient("project", self.load_project_layer()) {
                merged = project;
            }
            if let Some(platform) = lenient("user platform", self.load_user_platform_layer()) {
                merged.merge_from(&platform);
            }
            if let Some(user) = lenient("user", self.load_user_layer()) {
                merged.merge_from(&user);
            }
        } else if layer == ConfigLayer::Project {
            // Project's parent is UserPlatform + User
            if let Some(platform) = lenient("user platform", self.load_user_platform_layer()) {
                merged = platform;
            }
            if let Some(user) = lenient("user", self.load_user_layer()) {
                merged.merge_from(&user);
            }
        }
        // User layer's parent is empty (defaults handled during resolve)

        Ok(merged)
    }

    /// Determine which layer each setting value comes from.
    /// Returns a map of JSON pointer paths to their source layer.
    pub fn get_layer_sources(
        &self,
    ) -> Result<std::collections::HashMap<String, ConfigLayer>, ConfigError> {
        use std::collections::HashMap;

        let mut sources: HashMap<String, ConfigLayer> = HashMap::new();

        // Load each layer and mark which paths come from it
        // Check layers in precedence order (highest first)
        // Session layer takes priority, then Project, then User, then System defaults

        if let Some(session) = self.load_session_layer()? {
            let json = serde_json::to_value(&session).unwrap_or_default();
            collect_paths(&json, "", &mut |path| {
                sources.insert(path, ConfigLayer::Session);
            });
        }

        if let Some(project) = self.load_project_layer()? {
            let json = serde_json::to_value(&project).unwrap_or_default();
            collect_paths(&json, "", &mut |path| {
                sources.entry(path).or_insert(ConfigLayer::Project);
            });
        }

        if let Some(user) = self.load_user_layer()? {
            let json = serde_json::to_value(&user).unwrap_or_default();
            collect_paths(&json, "", &mut |path| {
                sources.entry(path).or_insert(ConfigLayer::User);
            });
        }

        // Any path not in the map comes from System defaults (implicitly)

        Ok(sources)
    }
}

/// Recursively collect all non-null leaf paths in a JSON value.
fn collect_paths<F>(value: &Value, prefix: &str, collector: &mut F)
where
    F: FnMut(String),
{
    match value {
        Value::Object(map) => {
            for (key, val) in map {
                let path = if prefix.is_empty() {
                    format!("/{}", key)
                } else {
                    format!("{}/{}", prefix, key)
                };
                collect_paths(val, &path, collector);
            }
        }
        Value::Null => {} // Skip nulls (unset in partial config)
        _ => {
            // Leaf value - collect this path
            collector(prefix.to_string());
        }
    }
}

/// A loaded layer, or `None` (with a warning) when it couldn't be read or
/// parsed: one bad file is skipped rather than resetting the others or
/// blocking saves to them.
fn skip_unloadable_layer(
    name: &str,
    loaded: Result<Option<PartialConfig>, ConfigError>,
) -> Option<PartialConfig> {
    match loaded {
        Ok(partial) => partial,
        Err(e) => {
            tracing::warn!("Ignoring the {} config layer: {}", name, e);
            None
        }
    }
}

/// Put the invalid fields `removed` (pruned from the layer file `original`,
/// leaving `existing`, as serialized from its [`PartialConfig`]) back into
/// `merged`, the value about to be written to `path`, so a save doesn't
/// silently delete what the user wrote. A field
/// the save itself sets keeps the saved value. An invalid array element goes
/// back at its index when the save left that array as the file had it
/// (less the invalid elements); when the save replaced the array, the
/// element is dropped with a warning.
fn restore_invalid_fields(
    merged: &mut Value,
    original: &Value,
    existing: &Value,
    removed: &[(String, String)],
    path: &Path,
) {
    // Whether each array that lost elements was saved as the file had it,
    // decided before any element goes back in.
    let mut arrays_kept = std::collections::HashMap::new();
    for (pointer, _) in removed {
        let Some((parent, _)) = pointer.rsplit_once('/') else {
            continue;
        };
        if let Some(Value::Array(_)) = existing.pointer(parent) {
            arrays_kept
                .entry(parent.to_string())
                .or_insert_with(|| merged.pointer(parent) == existing.pointer(parent));
        }
    }
    for (pointer, _) in removed {
        let Some(value) = original.pointer(pointer) else {
            continue;
        };
        let Some((parent, last)) = pointer.rsplit_once('/') else {
            continue;
        };
        match arrays_kept.get(parent) {
            Some(true) => {
                if let (Some(Value::Array(items)), Ok(index)) =
                    (merged.pointer_mut(parent), last.parse::<usize>())
                {
                    items.insert(index.min(items.len()), value.clone());
                }
            }
            Some(false) => tracing::warn!(
                "{}: dropping invalid setting \"{}\" as \"{}\" is replaced",
                path.display(),
                pointer,
                parent
            ),
            None => {
                if merged.pointer(pointer).is_none_or(Value::is_null) {
                    insert_at_pointer(merged, pointer, value.clone());
                }
            }
        }
    }
}

/// Set the object key at JSON pointer `pointer` (escaped segments) in
/// `root` to `value`, creating intermediate objects as needed.
fn insert_at_pointer(root: &mut Value, pointer: &str, value: Value) {
    let segments: Vec<String> = pointer
        .split('/')
        .skip(1)
        .map(|seg| seg.replace("~1", "/").replace("~0", "~"))
        .collect();
    let Some((last, parents)) = segments.split_last() else {
        return;
    };
    let mut current = root;
    for seg in parents {
        let Value::Object(map) = current else {
            return;
        };
        current = map
            .entry(seg.clone())
            .or_insert_with(|| Value::Object(Default::default()));
    }
    if let Value::Object(map) = current {
        map.insert(last.clone(), value);
    }
}

/// Upper bound on the fields [`prune_invalid_fields`] drops from one layer,
/// so a file that is wrong throughout stops early and fails as a whole.
const MAX_PRUNED_FIELDS: usize = 32;

/// Remove the fields that stop `value` from deserializing as a
/// [`PartialConfig`], returning each removed field's JSON pointer with the
/// error it caused.
///
/// serde reports only the first error, without a path, so the object is
/// built back up key by key: a key is kept when the result still
/// deserializes with it added. An object that doesn't fit as a whole is
/// rebuilt the same way, one level down, when an empty object fits in its
/// place (otherwise, e.g. a struct with a required field, it is dropped
/// whole). An array that doesn't fit is rebuilt element by element when an
/// empty array fits, so one bad entry (say a keybinding with `"key": 5`)
/// goes on its own, reported at its index in the original array. Scalars
/// and array elements are kept or dropped whole. When the root isn't an
/// object, or more than [`MAX_PRUNED_FIELDS`] fields would go, nothing is
/// removed and the layer fails as a whole.
fn prune_invalid_fields(value: &mut Value) -> Vec<(String, String)> {
    if serde_json::from_value::<PartialConfig>(value.clone()).is_ok() {
        return Vec::new();
    }
    let Value::Object(original) = value.clone() else {
        return Vec::new();
    };
    let mut built = Value::Object(serde_json::Map::new());
    let mut removed = Vec::new();
    rebuild_valid_object(&mut built, &mut Vec::new(), original, &mut removed);
    if removed.is_empty() || removed.len() > MAX_PRUNED_FIELDS {
        return Vec::new();
    }
    *value = built;
    removed
}

/// Add the keys of `original` one by one to the (empty) object at `path` in
/// `root`, keeping those with which `root` still deserializes (see
/// [`prune_invalid_fields`]). Dropped keys are appended to `removed`.
fn rebuild_valid_object(
    root: &mut Value,
    path: &mut Vec<String>,
    original: serde_json::Map<String, Value>,
    removed: &mut Vec<(String, String)>,
) {
    for (key, child) in original {
        path.push(key);
        match try_insert_path(root, path, child.clone()) {
            Ok(()) => {}
            Err(err) => match child {
                Value::Object(child_map)
                    if !child_map.is_empty()
                        && try_insert_path(root, path, Value::Object(Default::default()))
                            .is_ok() =>
                {
                    rebuild_valid_object(root, path, child_map, removed);
                }
                Value::Array(items)
                    if !items.is_empty()
                        && try_insert_path(root, path, Value::Array(Vec::new())).is_ok() =>
                {
                    rebuild_valid_array(root, path, items, removed);
                }
                _ => removed.push((json_pointer(path), err)),
            },
        }
        path.pop();
    }
}

/// Append the elements of `original` one by one to the (empty) array at
/// `path` in `root`, keeping those with which `root` still deserializes.
/// Dropped elements are appended to `removed` at their index in `original`.
fn rebuild_valid_array(
    root: &mut Value,
    path: &[String],
    original: Vec<Value>,
    removed: &mut Vec<(String, String)>,
) {
    let pointer = json_pointer(path);
    for (index, item) in original.into_iter().enumerate() {
        let Some(Value::Array(items)) = root.pointer_mut(&pointer) else {
            return;
        };
        items.push(item);
        if let Err(e) = serde_json::from_value::<PartialConfig>(root.clone()) {
            if let Some(Value::Array(items)) = root.pointer_mut(&pointer) {
                items.pop();
            }
            removed.push((format!("{}/{}", pointer, index), e.to_string()));
        }
    }
}

/// Set the key at `path` in `root` to `value` if `root` still deserializes
/// as a [`PartialConfig`]; otherwise leave `root` as it was and return the
/// error.
fn try_insert_path(root: &mut Value, path: &[String], value: Value) -> Result<(), String> {
    let Some((last, parents)) = path.split_last() else {
        return Err("empty path".to_string());
    };
    let Some(Value::Object(map)) = root.pointer_mut(&json_pointer(parents)) else {
        return Err("parent is not an object".to_string());
    };
    map.insert(last.clone(), value);
    match serde_json::from_value::<PartialConfig>(root.clone()) {
        Ok(_) => Ok(()),
        Err(e) => {
            remove_path(root, path);
            Err(e.to_string())
        }
    }
}

/// Remove the object key at `path` (a list of unescaped segments).
fn remove_path(root: &mut Value, path: &[String]) {
    let Some((last, parents)) = path.split_last() else {
        return;
    };
    if let Some(Value::Object(map)) = root.pointer_mut(&json_pointer(parents)) {
        map.remove(last);
    }
}

/// Build a JSON pointer from path segments, escaping `~` and `/`.
fn json_pointer(path: &[String]) -> String {
    path.iter()
        .map(|seg| format!("/{}", seg.replace('~', "~0").replace('/', "~1")))
        .collect()
}

/// Calculate the delta between a partial config and its parent.
/// Returns a PartialConfig containing only values that differ from parent.
fn diff_partial_config(current: &PartialConfig, parent: &PartialConfig) -> PartialConfig {
    // Convert both to JSON values and diff them
    let current_json = serde_json::to_value(current).unwrap_or_default();
    let parent_json = serde_json::to_value(parent).unwrap_or_default();

    let diff = json_diff(&parent_json, &current_json);

    // Convert diff back to PartialConfig
    serde_json::from_value(diff).unwrap_or_default()
}

impl Config {
    /// Get the system config file paths (without local/working directory).
    ///
    /// On macOS, prioritizes the user's `config.json` — in the resolved config
    /// directory (`$XDG_CONFIG_HOME/fresh` when that variable is absolute,
    /// otherwise `~/.config/fresh`), else still in `~/.config/fresh` — then the
    /// standard system config directory. An install that predates
    /// `XDG_CONFIG_HOME` therefore still finds the config it wrote before the
    /// upgrade — see [`Config::macos_config_path`] and
    /// [`crate::data_dir::xdg_dir_with_continuity`].
    fn system_config_paths() -> Vec<PathBuf> {
        let mut paths = Vec::with_capacity(2);

        #[cfg(target_os = "macos")]
        if let Some(path) = Self::macos_config_path(
            DirectoryContext::default_config_dir().as_deref(),
            dirs::home_dir().as_deref(),
        ) {
            paths.push(path);
        }

        // Standard system paths (XDG on Linux, AppSupport on macOS, Roaming on Windows)
        if let Some(config_dir) = dirs::config_dir() {
            let path = config_dir.join("fresh").join(Config::FILENAME);
            if !paths.contains(&path) && path.exists() {
                paths.push(path);
            }
        }

        paths
    }

    /// The user's `config.json` on macOS: in `resolved` if it is there, else in
    /// `~/.config/fresh` if it is there, else nowhere.
    ///
    /// Keyed on the *file*, not on the directory `resolved` names. The
    /// continuity rule hands back a directory, and a half-finished move can
    /// leave `$XDG_CONFIG_HOME/fresh` holding themes or plugins — enough to be
    /// the directory in use — while `config.json` is still in `~/.config/fresh`.
    /// Only the `config.json` that exists can be read, so this follows the file.
    /// Without the second candidate the next stop is
    /// `dirs::config_dir()/fresh/config.json` (`~/Library/Application
    /// Support/fresh`), which a `~/.config` install has never written, and
    /// `find_config_path` returns `None` — the user's settings read as absent
    /// while the file sits in plain sight.
    #[cfg(any(target_os = "macos", test))]
    fn macos_config_path(resolved: Option<&Path>, home: Option<&Path>) -> Option<PathBuf> {
        [
            resolved.map(Path::to_path_buf),
            home.map(|p| p.join(".config").join("fresh")),
        ]
        .into_iter()
        .flatten()
        .map(|dir| dir.join(Config::FILENAME))
        .find(|path| path.exists())
    }

    /// Get all config search paths, checking local (working directory) first.
    ///
    /// Search order:
    /// 1. `{working_dir}/config.json` (project-local config)
    /// 2. System config paths (see `system_config_paths()`)
    ///
    /// Only returns paths that exist on disk.
    fn config_search_paths(working_dir: &Path) -> Vec<PathBuf> {
        let local = Self::local_config_path(working_dir);
        let mut paths = Vec::with_capacity(3);

        if local.exists() {
            paths.push(local);
        }

        paths.extend(Self::system_config_paths());
        paths
    }

    /// Find the first existing config file, checking local directory first.
    ///
    /// Returns `None` if no config file exists anywhere.
    pub fn find_config_path(working_dir: &Path) -> Option<PathBuf> {
        Self::config_search_paths(working_dir).into_iter().next()
    }

    /// Load the startup config the way every entry point (terminal, daemon,
    /// GUI) does: from the `--config` file alone when one is given, otherwise
    /// from the layers. Returns `dir_context` with that file recorded as the
    /// User config file, so saves go back to the file that was read (#3851).
    pub fn load_for_startup(
        dir_context: DirectoryContext,
        config_file: Option<&Path>,
        working_dir: &Path,
    ) -> Result<(Self, DirectoryContext), ConfigError> {
        match config_file {
            Some(path) => Ok((
                Self::load_from_file(path)?,
                dir_context.with_config_file(path),
            )),
            None => Ok((
                Self::load_with_layers(&dir_context, working_dir),
                dir_context,
            )),
        }
    }

    /// Load configuration using the 4-level layer system.
    ///
    /// Merges layers in precedence order: Session > Project > User > System
    /// Falls back to defaults for any unspecified values.
    pub fn load_with_layers(dir_context: &DirectoryContext, working_dir: &Path) -> Self {
        let resolver = ConfigResolver::new(dir_context.clone(), working_dir.to_path_buf());
        match resolver.resolve() {
            Ok(config) => {
                tracing::info!("Loaded layered config for {}", working_dir.display());
                config
            }
            Err(e) => {
                tracing::warn!("Failed to load layered config: {}, using defaults", e);
                Self::default()
            }
        }
    }

    /// Read the raw user config file content as JSON.
    ///
    /// This returns the sparse user config (only what's in the file, not merged
    /// with defaults). Useful for plugins that need to distinguish between
    /// user-set values and defaults.
    ///
    /// Checks the working directory first, if the user trusts it (it may be a
    /// stranger's repository), then system paths.
    pub fn read_user_config_raw(
        dir_context: &DirectoryContext,
        working_dir: &Path,
    ) -> serde_json::Value {
        let resolver = ConfigResolver::new(dir_context.clone(), working_dir.to_path_buf());
        let local = Self::local_config_path(working_dir);
        let trusted = resolver.folder_is_trusted();
        for path in Self::config_search_paths(working_dir) {
            if path == local && !trusted {
                continue;
            }
            if let Ok(contents) = std::fs::read_to_string(&path) {
                match crate::config::parse_config_jsonc(&contents) {
                    Ok(value) => return value,
                    Err(e) => {
                        tracing::warn!("Failed to parse config from {}: {}", path.display(), e);
                    }
                }
            }
        }
        serde_json::Value::Object(serde_json::Map::new())
    }
}

/// Compute the difference between two JSON values.
/// Returns only the parts of `current` that differ from `defaults`.
fn json_diff(defaults: &serde_json::Value, current: &serde_json::Value) -> serde_json::Value {
    use serde_json::Value;

    match (defaults, current) {
        // Both are objects - recursively diff
        (Value::Object(def_map), Value::Object(cur_map)) => {
            let mut result = serde_json::Map::new();

            for (key, cur_val) in cur_map {
                if let Some(def_val) = def_map.get(key) {
                    // Key exists in both - recurse
                    let diff = json_diff(def_val, cur_val);
                    // Only include if there's an actual difference
                    if !is_empty_diff(&diff) {
                        result.insert(key.clone(), diff);
                    }
                } else {
                    // Key only in current - include it, but strip empty defaults
                    // (no `existing` here: this diff is against built-in
                    // defaults, not a user-authored file)
                    if let Some(stripped) = strip_empty_defaults(cur_val.clone(), None) {
                        result.insert(key.clone(), stripped);
                    }
                }
            }

            Value::Object(result)
        }
        // For arrays and primitives, include if different
        _ => {
            // Treat empty string as "not set" - don't include in diff
            if let Value::String(s) = current {
                if s.is_empty() {
                    return Value::Object(serde_json::Map::new()); // No diff
                }
            }
            if defaults == current {
                Value::Object(serde_json::Map::new()) // Empty object signals "no diff"
            } else {
                current.clone()
            }
        }
    }
}

/// Check if a diff result represents "no changes"
fn is_empty_diff(value: &serde_json::Value) -> bool {
    match value {
        serde_json::Value::Object(map) => map.is_empty(),
        _ => false,
    }
}

/// Directory paths for editor state and configuration
///
/// This struct holds all directory paths that the editor needs.
/// Only the top-level `main` function should use `dirs::*` to construct this;
/// all other code should receive it by construction/parameter passing.
///
/// This design ensures:
/// - Tests can use isolated temp directories
/// - Parallel tests don't interfere with each other
/// - No hidden global state dependencies
#[derive(Debug, Clone)]
pub struct DirectoryContext {
    /// Data directory for persistent state (recovery, workspaces, history)
    /// e.g., ~/.local/share/fresh on Linux, ~/Library/Application Support/fresh on macOS
    /// (or `$XDG_DATA_HOME/fresh` once that directory holds the install's
    /// files; see `data_dir::system_data_dir`)
    pub data_dir: std::path::PathBuf,

    /// Config directory for user configuration
    /// e.g., ~/.config/fresh on Linux and macOS (or `$XDG_CONFIG_HOME/fresh`
    /// once that directory holds the install's files; see
    /// `DirectoryContext::default_config_dir`)
    pub config_dir: std::path::PathBuf,

    /// User's home directory (for file open dialog shortcuts)
    pub home_dir: Option<std::path::PathBuf>,

    /// User's documents directory (for file open dialog shortcuts)
    pub documents_dir: Option<std::path::PathBuf>,

    /// User's downloads directory (for file open dialog shortcuts)
    pub downloads_dir: Option<std::path::PathBuf>,

    /// The config file given with `--config`, when there is one.
    ///
    /// That file replaces the layered config system: it is the only file
    /// read at startup, so it is also where the User layer lives —
    /// [`Self::config_path`] returns it, and every User-layer write (Settings
    /// UI, theme and toggle saves, keybinding editor) goes to it rather than
    /// to `config_dir/config.json`, which nothing would read back (#3851).
    /// [`ConfigResolver`] reads no other layer while it is set.
    pub config_file: Option<std::path::PathBuf>,
}

impl DirectoryContext {
    /// Create a DirectoryContext from the system directories
    /// This should ONLY be called from main()
    pub fn from_system() -> std::io::Result<Self> {
        let data_dir = crate::data_dir::system_data_dir().ok_or_else(|| {
            std::io::Error::new(
                std::io::ErrorKind::NotFound,
                "Could not determine data directory",
            )
        })?;

        let config_dir = Self::default_config_dir().ok_or_else(|| {
            std::io::Error::new(
                std::io::ErrorKind::NotFound,
                "Could not determine config directory",
            )
        })?;

        Ok(Self {
            data_dir,
            config_dir,
            home_dir: dirs::home_dir(),
            documents_dir: dirs::document_dir(),
            downloads_dir: dirs::download_dir(),
            config_file: None,
        })
    }

    /// Use `path` (the `--config` file) as the User config file; see
    /// [`Self::config_file`]. A relative path is made absolute against the
    /// current directory, so it keeps naming the same file if the editor's
    /// working directory changes later.
    pub fn with_config_file(mut self, path: &std::path::Path) -> Self {
        self.config_file = Some(std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf()));
        self
    }

    /// Create a DirectoryContext for testing with a temp directory
    /// All paths point to subdirectories within the provided temp_dir
    pub fn for_testing(temp_dir: &std::path::Path) -> Self {
        Self {
            data_dir: temp_dir.join("data"),
            config_dir: temp_dir.join("config"),
            home_dir: Some(temp_dir.join("home")),
            documents_dir: Some(temp_dir.join("documents")),
            downloads_dir: Some(temp_dir.join("downloads")),
            config_file: None,
        }
    }

    /// Get the recovery directory path
    pub fn recovery_dir(&self) -> std::path::PathBuf {
        self.data_dir.join("recovery")
    }

    /// Get the workspaces directory path
    pub fn workspaces_dir(&self) -> std::path::PathBuf {
        self.data_dir.join("workspaces")
    }

    /// Per-project state directory: all persistent state for one workspace
    /// lives under here (workspace trust today; room for more). Keyed by the
    /// canonicalized working directory (so symlinked spellings of the same
    /// project share state) under the shared `workspaces/` location. Using a
    /// directory per project — rather than one shared file — keeps concurrent
    /// `fresh` processes on different projects from contending over a single
    /// file.
    ///
    // TODO(workspace-state): consolidate the rest of a project's persistent
    // state into this directory. Today the workspace snapshot still lives
    // beside it as `workspaces/<encoded>.json`, and recovery/history live
    // under their own `data_dir` subtrees. Migrate them to
    // `project_state_dir(working_dir)/{workspace,recovery,history}.json` (with
    // a one-time move of the legacy paths, falling back to read-old/write-new)
    // so a project's full state is self-contained in one directory.
    pub fn project_state_dir(&self, working_dir: &std::path::Path) -> std::path::PathBuf {
        Self::project_state_dir_in(&self.data_dir, working_dir)
    }

    /// [`Self::project_state_dir`] for the data directory `data_dir`: where
    /// a workspace server that knows only the editor's data directory keeps
    /// a project's state, the same place the editor does.
    pub fn project_state_dir_in(
        data_dir: &std::path::Path,
        working_dir: &std::path::Path,
    ) -> std::path::PathBuf {
        let canonical = working_dir
            .canonical()
            .unwrap_or_else(|_| working_dir.to_path_buf());
        data_dir
            .join("workspaces")
            .join(crate::path_encode::encode_path_for_filename(&canonical))
    }

    /// [`Self::project_state_dir_in`] for a folder on the machine `place`
    /// (a filesystem's [`FileSystem::trust_place`]): `None` for this
    /// machine's, else a directory per host, under which the folder's path
    /// is the host's, as given (not canonicalized here, where it means
    /// nothing). Never a local folder's directory, whatever the path.
    ///
    /// [`FileSystem::trust_place`]: crate::model::filesystem::FileSystem::trust_place
    pub fn project_state_dir_at(
        data_dir: &std::path::Path,
        place: Option<&str>,
        working_dir: &std::path::Path,
    ) -> std::path::PathBuf {
        match place {
            None => Self::project_state_dir_in(data_dir, working_dir),
            Some(place) => data_dir
                .join("remote-workspaces")
                .join(crate::path_encode::encode_path_for_filename(
                    std::path::Path::new(place),
                ))
                .join(crate::path_encode::encode_path_for_filename(working_dir)),
        }
    }

    /// Get the history file path for a specific prompt type
    /// This is the generic method used by prompt_histories HashMap.
    /// history_name can be: "search", "replace", "goto_line", "plugin:custom_name", etc.
    pub fn prompt_history_path(&self, history_name: &str) -> std::path::PathBuf {
        // Sanitize the name for filesystem safety (replace : with _)
        let safe_name = history_name.replace(':', "_");
        self.data_dir.join(format!("{}_history.json", safe_name))
    }

    /// Get the terminals root directory
    pub fn terminals_dir(&self) -> std::path::PathBuf {
        self.data_dir.join("terminals")
    }

    /// Get the terminal directory for a specific working directory
    /// (`<data_dir>/terminals/<key>/`; see [`Self::keyed_dir_for`]).
    pub fn terminal_dir_for(&self, working_dir: &std::path::Path) -> std::path::PathBuf {
        Self::keyed_dir_for(&self.terminals_dir(), working_dir)
    }

    /// The directory under `base` that holds what the editor keeps about
    /// `path`.
    ///
    /// A directory an earlier release made under the spelled-out
    /// [`encode_path_for_filename`](crate::path_encode::encode_path_for_filename)
    /// name is used while it exists, and is checked first, so anything already
    /// on disk resolves exactly as it did before. It is not renamed: the
    /// workspace snapshot records scrollback files by absolute path and plugins
    /// find their per-worktree state through this lookup. Paths with no
    /// directory yet get the short
    /// [`storage_key_for_path`](crate::path_encode::storage_key_for_path) name
    /// (sinelaw/fresh#1971). `path` is used as given, not canonicalised, as
    /// it always was.
    fn keyed_dir_for(base: &std::path::Path, path: &std::path::Path) -> std::path::PathBuf {
        let legacy = base.join(crate::path_encode::encode_path_for_filename(path));
        if legacy.is_dir() {
            return legacy;
        }
        base.join(crate::path_encode::storage_key_for_path(path))
    }

    /// Every terminal directory kept for `working_dir`, ready to be removed
    /// as a unit (trashed or deleted) once the workspace is gone.
    ///
    /// Both names are returned when both exist, so a workspace whose data
    /// ended up under each is not half-removed. A legacy directory is first
    /// renamed to a short sibling: its spelled-out name can be up to
    /// `NAME_MAX` bytes, and the trash names its record `<name>.trashinfo`,
    /// which then does not fit (`File name too long`) and the directory stays
    /// behind. Renaming is safe at this point because the workspace and its
    /// snapshot are being dropped too. If the rename fails, the directory is
    /// returned under its old name, so the caller still tries to remove it.
    pub fn terminal_dirs_for_removal(
        &self,
        working_dir: &std::path::Path,
    ) -> Vec<std::path::PathBuf> {
        let base = self.terminals_dir();
        let key = crate::path_encode::storage_key_for_path(working_dir);
        let keyed = base.join(&key);
        let legacy = base.join(crate::path_encode::encode_path_for_filename(working_dir));
        let mut dirs = Vec::new();
        if keyed.is_dir() {
            dirs.push(keyed);
        }
        if legacy.is_dir() {
            let short = base.join(format!("{key}.legacy"));
            dirs.push(
                if !short.exists() && std::fs::rename(&legacy, &short).is_ok() {
                    short
                } else {
                    legacy
                },
            );
        }
        dirs
    }

    /// Per-working-directory data root (`<data_dir>/workdirs/<key>/`; see
    /// [`Self::keyed_dir_for`]).
    /// The canonical home for plugin state that should be scoped to a single
    /// project root / worktree rather than shared across all of them — each
    /// worktree gets its own subtree. Plugins reach this via
    /// `editor.getWorkingDataDir()`.
    pub fn working_data_dir_for(&self, working_dir: &std::path::Path) -> std::path::PathBuf {
        Self::keyed_dir_for(&self.data_dir.join("workdirs"), working_dir)
    }

    /// Get the User config file path: the `--config` file when one was
    /// given, otherwise `config.json` in the config directory.
    pub fn config_path(&self) -> std::path::PathBuf {
        match &self.config_file {
            Some(path) => path.clone(),
            None => self.config_dir.join(Config::FILENAME),
        }
    }

    /// Get the themes directory path
    pub fn themes_dir(&self) -> std::path::PathBuf {
        self.config_dir.join("themes")
    }

    /// Get the grammars directory path
    pub fn grammars_dir(&self) -> std::path::PathBuf {
        self.config_dir.join("grammars")
    }

    /// Get the plugins directory path
    pub fn plugins_dir(&self) -> std::path::PathBuf {
        self.config_dir.join("plugins")
    }

    /// Get the default config directory path (static/internal version).
    ///
    /// This is used internally by `from_system()` to determine the config
    /// directory, and by `Config::system_config_paths()` on every config load.
    /// Those two must never disagree, so the answer is resolved once per
    /// process and frozen — see [`crate::data_dir::OnceDir`].
    ///
    /// On macOS, an absolute `XDG_CONFIG_HOME` selects `$XDG_CONFIG_HOME/fresh`,
    /// unless the install's config files are still in `~/.config/fresh` — see
    /// [`crate::data_dir::xdg_dir_with_continuity`]. A relative or empty value is
    /// ignored. Linux already follows the variable through `dirs::config_dir()`.
    fn default_config_dir() -> Option<PathBuf> {
        static RESOLVED: crate::data_dir::OnceDir = crate::data_dir::OnceDir::new();
        RESOLVED.get(Self::resolve_default_config_dir)
    }

    /// The resolution [`DirectoryContext::default_config_dir`] freezes. Call it
    /// through that, not here: two calls can answer differently.
    fn resolve_default_config_dir() -> Option<PathBuf> {
        #[cfg(target_os = "macos")]
        {
            Self::macos_config_dir(
                std::env::var_os("XDG_CONFIG_HOME").as_deref(),
                dirs::home_dir().as_deref(),
            )
        }

        #[cfg(not(target_os = "macos"))]
        {
            dirs::config_dir().map(|p| p.join("fresh"))
        }
    }

    /// macOS config directory: the XDG override once its files are there, or
    /// `home/.config/fresh`.
    ///
    /// Everything the editor reads and writes under the config directory —
    /// [`Self::config_path`], [`Self::themes_dir`], [`Self::grammars_dir`],
    /// [`Self::plugins_dir`] — follows this one answer, which is why the
    /// continuity rule keys on the directory's contents rather than on it
    /// merely existing: `mkdir` alone would move all four onto an empty
    /// directory at once.
    #[cfg(any(target_os = "macos", test))]
    fn macos_config_dir(xdg_config_home: Option<&OsStr>, home: Option<&Path>) -> Option<PathBuf> {
        crate::data_dir::xdg_dir_with_continuity(
            crate::data_dir::fresh_dir_from_xdg(xdg_config_home),
            home.map(|p| p.join(".config").join("fresh")),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::TempDir;

    /// The orchestrator keeps a workspace inside the data dir, under a slug of
    /// the repository path, so the spelled-out encoding of that root repeated
    /// the data dir and the repo path, escaped every `_` as `%5F`, and for a
    /// realistic root folded to `NAME_MAX`. The trash then could not write
    /// `<name>.trashinfo`, so deleting the workspace left its scrollback
    /// behind (sinelaw/fresh#1971).
    fn nested_workspace_root(ctx: &DirectoryContext) -> std::path::PathBuf {
        let root = ctx
            .data_dir
            .join("orchestrator")
            .join("home_some_user_with_a_long_name_code_my_repo_checkout".repeat(4))
            .join("gamma-very-long-session-name-for-truncation-test");
        let legacy = crate::path_encode::encode_path_for_filename(&root);
        assert!(
            legacy.len() + ".trashinfo".len() > 255,
            "precondition: the old name is too long for the trash ({} bytes)",
            legacy.len()
        );
        root
    }

    #[test]
    fn a_nested_workspace_gets_a_short_single_encoding_storage_dir() {
        let tmp = TempDir::new().unwrap();
        let ctx = DirectoryContext::for_testing(tmp.path());
        let root = nested_workspace_root(&ctx);

        for dir in [ctx.terminal_dir_for(&root), ctx.working_data_dir_for(&root)] {
            let name = dir.file_name().unwrap().to_str().unwrap().to_string();
            assert!(
                name.len() + ".trashinfo".len() <= 255,
                "room for a suffix: {} bytes in {name}",
                name.len()
            );
            assert!(!name.contains('%'), "one encoding, no escapes: {name}");
            assert!(
                name.starts_with("gamma-very-long-session-name-for-truncation-test-"),
                "the workspace's own name stays readable: {name}"
            );
        }
    }

    /// Directories an earlier release created under the spelled-out name keep
    /// being used, and win over the new name, so anything already on disk
    /// resolves as before: a workspace snapshot records its terminals'
    /// scrollback by absolute path, and plugins find their per-worktree state
    /// through this lookup.
    #[test]
    fn an_existing_legacy_storage_dir_is_still_found() {
        let tmp = TempDir::new().unwrap();
        let ctx = DirectoryContext::for_testing(tmp.path());
        let project = tmp.path().join("work_dir").join("my_repo");

        let fresh_terminal = ctx.terminal_dir_for(&project);
        assert!(fresh_terminal
            .file_name()
            .unwrap()
            .to_str()
            .unwrap()
            .starts_with("my_repo-"));

        let legacy_terminal = ctx
            .terminals_dir()
            .join(crate::path_encode::encode_path_for_filename(&project));
        let legacy_workdir = ctx
            .data_dir
            .join("workdirs")
            .join(crate::path_encode::encode_path_for_filename(&project));
        std::fs::create_dir_all(&fresh_terminal).unwrap();
        std::fs::create_dir_all(&legacy_terminal).unwrap();
        std::fs::create_dir_all(&legacy_workdir).unwrap();
        assert_eq!(ctx.terminal_dir_for(&project), legacy_terminal);
        assert_eq!(ctx.working_data_dir_for(&project), legacy_workdir);
    }

    /// Removing a workspace's terminal state has to reach every directory it
    /// has, under names the trash can record: an existing legacy directory
    /// from before the short key is too long for `<name>.trashinfo`, which
    /// is the case the short key alone cannot fix (sinelaw/fresh#1971).
    #[test]
    fn terminal_dirs_for_removal_covers_both_names_and_shortens_legacy() {
        let tmp = TempDir::new().unwrap();
        let ctx = DirectoryContext::for_testing(tmp.path());
        let root = nested_workspace_root(&ctx);
        assert!(ctx.terminal_dirs_for_removal(&root).is_empty());

        let legacy = ctx
            .terminals_dir()
            .join(crate::path_encode::encode_path_for_filename(&root));
        std::fs::create_dir_all(&legacy).unwrap();
        std::fs::write(legacy.join("fresh-terminal-1.txt"), "scrollback").unwrap();
        let keyed = ctx
            .terminals_dir()
            .join(crate::path_encode::storage_key_for_path(&root));
        std::fs::create_dir_all(&keyed).unwrap();

        let dirs = ctx.terminal_dirs_for_removal(&root);
        assert_eq!(dirs.len(), 2, "{dirs:?}");
        assert!(dirs.contains(&keyed));
        for dir in &dirs {
            let name = dir.file_name().unwrap().to_str().unwrap();
            assert!(dir.is_dir(), "{dir:?}");
            assert!(name.len() + ".trashinfo".len() <= 255, "{name}");
        }
        assert!(!legacy.exists());
        let moved = dirs.iter().find(|d| **d != keyed).unwrap();
        assert_eq!(
            std::fs::read_to_string(moved.join("fresh-terminal-1.txt")).unwrap(),
            "scrollback"
        );
    }

    // These resolve against paths the function under test *probes*, so each
    // needs a workdir of its own: on shared `std::env::temp_dir()` paths a
    // leftover `real-home/.config/fresh` from any earlier run decides the
    // branch, and the assertion fails for a reason that has nothing to do with
    // the code (CONTRIBUTING, "Testing" #4).
    #[test]
    fn macos_config_dir_uses_xdg_without_changing_home() {
        let base = TempDir::new().unwrap();
        let xdg = base.path().join("config-home");
        let home = base.path().join("real-home");
        let resolved =
            DirectoryContext::macos_config_dir(Some(xdg.as_os_str()), Some(&home)).unwrap();
        assert_eq!(resolved, xdg.join("fresh"));
        assert_ne!(resolved, home.join(".config").join("fresh"));
    }

    #[test]
    fn macos_config_dir_keeps_dot_config_when_xdg_is_unset() {
        let base = TempDir::new().unwrap();
        let home = base.path().join("real-home");
        let resolved = DirectoryContext::macos_config_dir(None, Some(&home)).unwrap();
        assert_eq!(resolved, home.join(".config").join("fresh"));
    }

    #[test]
    fn macos_config_dir_stays_on_dot_config_until_the_install_moves() {
        let base = TempDir::new().unwrap();
        let home = base.path().join("home");
        let xdg = base.path().join("xdg");
        let dot_config = home.join(".config").join("fresh");
        std::fs::create_dir_all(&dot_config).unwrap();
        std::fs::write(dot_config.join(Config::FILENAME), r#"{"theme": "monokai"}"#).unwrap();

        assert_eq!(
            DirectoryContext::macos_config_dir(Some(xdg.as_os_str()), Some(&home)),
            Some(dot_config.clone()),
            "an existing config keeps being read after the upgrade"
        );

        // `docs/configuration/index.md` tells the user to create the directory
        // and move their files into it. Between the two halves of that step the
        // new directory is empty, and `config_dir` drives `config.json`,
        // `themes/`, `grammars/` and `plugins/` alike — so switching on `mkdir`
        // alone took all four away at once while the files sat in `~/.config`.
        std::fs::create_dir_all(xdg.join("fresh")).unwrap();
        assert_eq!(
            DirectoryContext::macos_config_dir(Some(xdg.as_os_str()), Some(&home)),
            Some(dot_config.clone()),
            "an empty new directory is not where the settings are"
        );

        std::fs::rename(
            dot_config.join(Config::FILENAME),
            xdg.join("fresh").join(Config::FILENAME),
        )
        .unwrap();
        assert_eq!(
            DirectoryContext::macos_config_dir(Some(xdg.as_os_str()), Some(&home)),
            Some(xdg.join("fresh")),
            "moving the files in is what switches it"
        );
    }

    /// A half-finished move can make `$XDG_CONFIG_HOME/fresh` the directory in
    /// use (it holds themes) while `config.json` is still in `~/.config/fresh`.
    /// Keying the candidate on the directory left that `config.json` unread and
    /// `find_config_path` falling through to `~/Library/Application
    /// Support/fresh/config.json`, which a `~/.config` install never wrote.
    #[test]
    fn macos_config_path_follows_the_file_not_the_directory() {
        let base = TempDir::new().unwrap();
        let home = base.path().join("home");
        let resolved = base.path().join("xdg").join("fresh");
        let dot_config = home.join(".config").join("fresh");
        std::fs::create_dir_all(resolved.join("themes")).unwrap();
        std::fs::create_dir_all(&dot_config).unwrap();
        std::fs::write(dot_config.join(Config::FILENAME), r#"{"theme": "monokai"}"#).unwrap();

        assert_eq!(
            Config::macos_config_path(Some(&resolved), Some(&home)),
            Some(dot_config.join(Config::FILENAME)),
            "the only config.json there is, is the one that gets read"
        );

        std::fs::write(resolved.join(Config::FILENAME), "{}").unwrap();
        assert_eq!(
            Config::macos_config_path(Some(&resolved), Some(&home)),
            Some(resolved.join(Config::FILENAME)),
            "the resolved directory wins once it has a config.json of its own"
        );
    }

    #[test]
    fn macos_config_path_is_none_when_no_config_json_exists() {
        let base = TempDir::new().unwrap();
        let home = base.path().join("home");
        let resolved = home.join(".config").join("fresh");
        std::fs::create_dir_all(&resolved).unwrap();

        assert_eq!(
            Config::macos_config_path(Some(&resolved), Some(&home)),
            None,
            "nothing to read here: fall through to the platform config dir"
        );
    }

    fn create_test_resolver() -> (TempDir, ConfigResolver) {
        let temp_dir = TempDir::new().unwrap();
        let dir_context = DirectoryContext::for_testing(temp_dir.path());
        let working_dir = temp_dir.path().join("project");
        std::fs::create_dir_all(&working_dir).unwrap();
        let resolver = ConfigResolver::new(dir_context, working_dir);
        (temp_dir, resolver)
    }

    /// Under `--config <file>` that file is the User layer (#3851): saves go
    /// to it, not to `config_dir/config.json`, and resolving reads only it,
    /// as startup does, so the live config after a save matches the next start.
    #[test]
    fn explicit_config_file_is_the_user_layer() {
        let temp_dir = TempDir::new().unwrap();
        let config_file = temp_dir.path().join("dotfiles").join("config.json");
        std::fs::create_dir_all(config_file.parent().unwrap()).unwrap();
        std::fs::write(&config_file, r#"{"theme": "dark"}"#).unwrap();
        let dir_context =
            DirectoryContext::for_testing(temp_dir.path()).with_config_file(&config_file);
        let default_user_config = dir_context.config_dir.join(Config::FILENAME);
        let working_dir = temp_dir.path().join("project");
        std::fs::create_dir_all(working_dir.join(".fresh")).unwrap();
        // Layers startup does not read under `--config`.
        std::fs::write(
            working_dir.join(".fresh").join("config.json"),
            r#"{"editor": {"tab_size": 8}}"#,
        )
        .unwrap();
        let resolver = ConfigResolver::new(dir_context, working_dir);

        assert_eq!(resolver.user_config_path(), config_file);

        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.theme.0, "dark");
        assert_eq!(
            config.editor.tab_size, 4,
            "the project layer is not read under --config"
        );

        config.editor.tab_size = 3;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();
        let mut changes = std::collections::HashMap::new();
        changes.insert("/auto_attach".to_string(), serde_json::json!(false));
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();

        assert!(!default_user_config.exists());
        let reloaded = Config::load_from_file(&config_file).unwrap();
        assert_eq!(reloaded.theme.0, "dark");
        assert_eq!(reloaded.editor.tab_size, 3);
        assert!(!reloaded.auto_attach);
        assert_eq!(resolver.resolve().unwrap().editor.tab_size, 3);
    }

    /// Only the user's own files set the default trust level: both files a
    /// repository can ship are ignored, by the reader and the merged config.
    #[test]
    fn default_trust_level_is_read_only_from_user_files() {
        let (_temp, resolver) = create_test_resolver();
        let trusted = r#"{"workspace_trust": {"default_level": "trusted"}, "theme": "light"}"#;
        write_user_and_project(&resolver, "{}", trusted);
        std::fs::write(resolver.session_config_path(), trusted).unwrap();
        let level = || ConfigResolver::default_trust_level(&resolver.dir_context);
        let config = resolver.resolve().unwrap();
        assert_eq!(config.theme.0, "light", "the rest of the layer is kept");
        assert_eq!(config.workspace_trust.default_level, DefaultTrustLevel::Ask);
        assert_eq!(level(), DefaultTrustLevel::Ask);

        std::fs::write(resolver.user_config_path(), trusted).unwrap();
        assert_eq!(level(), DefaultTrustLevel::Trusted);
        assert_eq!(
            resolver.resolve().unwrap().workspace_trust.default_level,
            DefaultTrustLevel::Trusted
        );

        // `--config` replaces the user's file.
        let file = resolver.working_dir.join("dotfiles.json");
        std::fs::write(
            &file,
            r#"{"workspace_trust": {"default_level": "blocked"}}"#,
        )
        .unwrap();
        let ctx = resolver.dir_context.clone().with_config_file(&file);
        assert_eq!(
            ConfigResolver::default_trust_level(&ctx),
            DefaultTrustLevel::Blocked
        );
    }

    /// The startup loader is what ties a `--config` file to where saves go:
    /// with one, the config comes from it alone and the User layer is it.
    #[test]
    fn load_for_startup_records_the_config_file() {
        let temp_dir = TempDir::new().unwrap();
        let working_dir = temp_dir.path().join("project");
        std::fs::create_dir_all(&working_dir).unwrap();
        let dir_context = DirectoryContext::for_testing(temp_dir.path());
        std::fs::create_dir_all(&dir_context.config_dir).unwrap();
        std::fs::write(dir_context.config_path(), r#"{"theme": "light"}"#).unwrap();
        let config_file = temp_dir.path().join("dotfiles.json");
        std::fs::write(&config_file, r#"{"theme": "dark"}"#).unwrap();

        let (config, ctx) =
            Config::load_for_startup(dir_context.clone(), Some(&config_file), &working_dir)
                .unwrap();
        assert_eq!(config.theme.0, "dark");
        assert_eq!(ctx.config_path(), config_file);

        let (config, ctx) = Config::load_for_startup(dir_context, None, &working_dir).unwrap();
        assert_eq!(config.theme.0, "light");
        assert_eq!(ctx.config_path(), ctx.config_dir.join(Config::FILENAME));
    }

    #[test]
    fn resolver_returns_defaults_when_no_config_files() {
        let (_temp, resolver) = create_test_resolver();
        let config = resolver.resolve().unwrap();

        // Should have system defaults
        assert_eq!(config.editor.tab_size, 4);
        assert!(config.editor.line_numbers);
    }

    #[test]
    fn resolver_loads_user_layer() {
        let (temp, resolver) = create_test_resolver();

        // Create user config
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"editor": {"tab_size": 2}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 2);
        assert!(config.editor.line_numbers); // Still default
        drop(temp);
    }

    #[test]
    fn resolver_loads_user_layer_with_comments() {
        // A user config annotated with JSONC comments and a trailing comma
        // must be honored, not silently dropped to defaults.
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{
                // I like a 7-space tab in this project
                "editor": {
                    "tab_size": 7, /* trailing comma below is allowed too */
                    "line_numbers": false,
                }
            }"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(
            config.editor.tab_size, 7,
            "commented user config should still apply tab_size"
        );
        assert!(
            !config.editor.line_numbers,
            "commented user config should still apply line_numbers"
        );
        drop(temp);
    }

    #[test]
    fn resolver_loads_project_layer_with_comments() {
        // The project `.fresh/config.json` layer must also tolerate comments.
        let (temp, resolver) = create_test_resolver();

        let project_config_path = resolver.project_config_write_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &project_config_path,
            "{\n  // project override\n  \"editor\": { \"tab_size\": 3 }\n}\n",
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 3);
        drop(temp);
    }

    #[test]
    fn save_preserves_external_commented_values() {
        // Saving a delta to a layer whose file already contains comments must
        // not wipe the user's other (commented) settings. The comment is not
        // required to survive, but the sibling values must.
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{
                // hand-edited by the user
                "editor": {
                    "tab_size": 7
                }
            }"#,
        )
        .unwrap();

        // Change a *different* field and save back to the user layer.
        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 7);
        config.editor.line_numbers = false;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        // The externally-set tab_size must survive the round-trip.
        let reloaded = resolver.resolve().unwrap();
        assert_eq!(
            reloaded.editor.tab_size, 7,
            "saving an unrelated field must not drop the commented tab_size"
        );
        assert!(!reloaded.editor.line_numbers);
        drop(temp);
    }

    #[test]
    fn clearing_default_lsp_args_persists_empty_and_survives_reload() {
        // Regression for #2549: replacing a default LSP server that takes args
        // (markdown → `marksman server`) with no arguments. The Settings UI
        // records the edited entry as a pending change with an empty `args`
        // array; saving it must (a) persist `"args": []` to disk rather than
        // stripping it as an empty default, and (b) resolve back to no args
        // instead of re-inheriting marksman's `server`.
        let (temp, resolver) = create_test_resolver();

        // Sanity: the default really does carry the `server` argument.
        let defaults = resolver.resolve().unwrap();
        assert_eq!(
            defaults.lsp["markdown"].as_slice()[0].args,
            Some(vec!["server".to_string()]),
            "precondition: default markdown LSP is `marksman server`"
        );

        // Simulate the Settings UI save: the markdown entry with args cleared.
        let mut changes = std::collections::HashMap::new();
        changes.insert(
            "/lsp/markdown".to_string(),
            serde_json::json!([{
                "command": "markdown-oxide",
                "enabled": true,
                "auto_start": false,
                "args": [],
            }]),
        );
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        // (a) The empty args array must be written to disk, not stripped.
        let saved = std::fs::read_to_string(resolver.user_config_path()).unwrap();
        let saved_json: serde_json::Value = serde_json::from_str(&saved).unwrap();
        assert_eq!(
            saved_json.pointer("/lsp/markdown/0/args"),
            Some(&serde_json::json!([])),
            "explicit empty args must be persisted, not dropped. File: {saved}"
        );

        // (b) On reload the server runs with no arguments, not the default.
        let reloaded = resolver.resolve().unwrap();
        let server = &reloaded.lsp["markdown"].as_slice()[0];
        assert_eq!(server.command, "markdown-oxide");
        assert_eq!(
            server.args,
            Some(vec![]),
            "cleared args must not re-inherit the default `server` argument"
        );
        assert!(server.args().is_empty());
        drop(temp);
    }

    #[test]
    fn load_from_file_accepts_comments() {
        // The explicit `--config <file>` path (Config::load_from_file) must
        // accept JSONC instead of refusing to start.
        let temp = TempDir::new().unwrap();
        let path = temp.path().join("config-with-comments.json");
        std::fs::write(
            &path,
            r#"{
                // 2-space tabs, no gutter
                "editor": {
                    "tab_size": 2,
                    "line_numbers": false /* turn off the gutter */
                }
            }"#,
        )
        .unwrap();

        let config = Config::load_from_file(&path).expect("commented --config file should load");
        assert_eq!(config.editor.tab_size, 2);
        assert!(!config.editor.line_numbers);
    }

    #[test]
    fn reconcile_preserves_comments_and_unchanged_inline_annotations() {
        // Direct unit test of the comment-preserving writer: changing one
        // field must keep every comment and leave the untouched field's inline
        // annotation byte-for-byte.
        let existing = "{\n  \
            // top-of-file note\n  \
            \"editor\": {\n    \
                \"tab_size\": 7, // my preferred width\n    \
                \"line_numbers\": true\n  \
            }\n\
        }\n";

        let target = serde_json::json!({
            "editor": { "tab_size": 7, "line_numbers": false }
        });

        let out =
            reconcile_preserving_comments(existing, &target).expect("object root should reconcile");

        assert!(
            out.contains("// top-of-file note"),
            "file comment lost:\n{out}"
        );
        assert!(
            out.contains("\"tab_size\": 7, // my preferred width"),
            "inline comment on the unchanged field should be untouched:\n{out}"
        );
        // The changed field was actually updated.
        let reparsed = crate::config::parse_config_jsonc(&out).unwrap();
        assert_eq!(
            reparsed.pointer("/editor/line_numbers"),
            Some(&serde_json::json!(false))
        );
    }

    #[test]
    fn reconcile_appends_new_key_without_disturbing_comments() {
        let existing = "{\n  // keep me\n  \"editor\": { \"tab_size\": 2 }\n}\n";
        let target = serde_json::json!({
            "editor": { "tab_size": 2 },
            "theme": "dark"
        });

        let out = reconcile_preserving_comments(existing, &target).unwrap();
        assert!(out.contains("// keep me"), "comment lost:\n{out}");
        let reparsed = crate::config::parse_config_jsonc(&out).unwrap();
        assert_eq!(reparsed.pointer("/theme"), Some(&serde_json::json!("dark")));
        assert_eq!(
            reparsed.pointer("/editor/tab_size"),
            Some(&serde_json::json!(2))
        );
    }

    #[test]
    fn save_changes_to_layer_preserves_user_comments() {
        // End-to-end through the Settings-UI save path: a commented user
        // config keeps its comments after a single field is changed.
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            "{\n  \
                // I like a 7-space tab in this project\n  \
                \"editor\": {\n    \
                    \"tab_size\": 7 /* keep this */\n  \
                }\n\
            }\n",
        )
        .unwrap();

        let mut changes: std::collections::HashMap<String, serde_json::Value> =
            std::collections::HashMap::new();
        changes.insert("/editor/line_numbers".to_string(), serde_json::json!(false));
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        let saved = std::fs::read_to_string(&user_config_path).unwrap();
        assert!(
            saved.contains("// I like a 7-space tab in this project"),
            "line comment must survive a settings save:\n{saved}"
        );
        assert!(
            saved.contains("/* keep this */"),
            "inline comment on the untouched field must survive:\n{saved}"
        );

        // Both the preserved and the newly written values resolve correctly.
        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 7);
        assert!(!config.editor.line_numbers);
        drop(temp);
    }

    #[test]
    fn reconcile_falls_back_for_non_object_root() {
        // A non-object existing document can't be edited in place; the writer
        // signals a fall-back so the caller pretty-prints fresh.
        assert!(reconcile_preserving_comments("[1, 2, 3]", &serde_json::json!({"a": 1})).is_none());
    }

    /// A realistic user config: comments in two places, a `keybindings` array,
    /// and a `languages` map. Mirrors the file from the data-loss report.
    const REALISTIC_USER_CONFIG: &str = r#"{
  "version": 2,
  "theme": "builtin://dracula",
  "editor": {
    // stuff that's really thingy
    "hide_current_line_on_selection": true,
    "auto_read_only": false,
    "indentation_guide": "all"
  },
  // file explorer hooray:
  "file_explorer": {
    "show_hidden": true,
    "custom_ignore_patterns": ["*.log"]
  },
  "keybindings": [
    {
      "key": "=",
      "modifiers": ["alt"],
      "action": "next_window"
    }
  ],
  "languages": {
    "go": {
      "extensions": ["go"],
      "grammar": "go",
      "use_tabs": true,
      "tab_size": 8,
      "formatter": {
        "command": "gofmt",
        "stdin": true,
        "timeout_ms": 10000
      },
      "format_on_save": true
    }
  },
  "check_for_updates": false
}
"#;

    /// Reproduces the original parse failure: the reported config is perfectly
    /// legitimate JSON-with-comments, but the strict `serde_json` parser the
    /// loader used to rely on rejects it (the `key must be a string` error from
    /// the bug report, raised at the first `//`). Our config loader must accept
    /// it and read every value correctly.
    #[test]
    fn realistic_commented_config_is_rejected_by_strict_json_but_accepted_by_loader() {
        // Original behavior: strict JSON cannot parse comments — this is the bug.
        assert!(
            serde_json::from_str::<serde_json::Value>(REALISTIC_USER_CONFIG).is_err(),
            "sanity: the sample must actually contain JSONC that strict JSON rejects"
        );

        // Fixed behavior: the loader parses it and the values are intact.
        let v = crate::config::parse_config_jsonc(REALISTIC_USER_CONFIG)
            .expect("loader must accept legitimate JSON-with-comments");
        assert_eq!(
            v.pointer("/theme"),
            Some(&serde_json::json!("builtin://dracula"))
        );
        assert_eq!(
            v.pointer("/languages/go/tab_size"),
            Some(&serde_json::json!(8))
        );
        assert_eq!(
            v.pointer("/keybindings/0/action"),
            Some(&serde_json::json!("next_window"))
        );
        assert_eq!(
            v.pointer("/file_explorer/custom_ignore_patterns/0"),
            Some(&serde_json::json!("*.log"))
        );
    }

    /// Reproduces the reported data-loss bug. Saving a single settings change
    /// onto an existing config file that fails to parse must NOT overwrite the
    /// whole file with just that change. The save must error (so the UI can
    /// alert) and leave the file byte-for-byte intact.
    ///
    /// Without the guard, `read_existing_json` returns an empty object for an
    /// unparseable file, the one change is applied on top, and the user's
    /// entire config is overwritten — exactly the failure that was reported.
    /// A meaningful empty collection the user wrote by hand — e.g.
    /// `"status_bar": {"left": []}` to empty the status bar, whose built-in
    /// default is non-empty — must survive an unrelated settings write.
    /// Before the `existing`-aware strip, any toggle persist funneled the
    /// whole file through `strip_empty_defaults` and silently deleted it.
    #[test]
    fn save_changes_preserves_user_authored_empty_values() {
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        // At the current version, so no migration touches the file: a save
        // brings an older one up to date first, and v1→v2 adds `{remote}` to
        // a customised `status_bar.left`, as loading it would.
        std::fs::write(
            &user_config_path,
            format!(
                "{{\n  \"version\": {CURRENT_CONFIG_VERSION},\n  \"editor\": {{\n    \"status_bar\": {{ \"left\": [] }},\n    \"theme\": \"\"\n  }}\n}}"
            ),
        )
        .unwrap();

        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/line_wrap".to_string(), serde_json::json!(false));
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        let after: serde_json::Value =
            crate::config::parse_config_jsonc(&std::fs::read_to_string(&user_config_path).unwrap())
                .unwrap();
        assert_eq!(
            after.pointer("/editor/status_bar/left"),
            Some(&serde_json::json!([])),
            "user-authored empty array must survive an unrelated write"
        );
        assert_eq!(
            after.pointer("/editor/theme"),
            Some(&serde_json::json!("")),
            "user-authored empty string must survive an unrelated write"
        );
        assert_eq!(
            after.pointer("/editor/line_wrap"),
            Some(&serde_json::json!(false))
        );
        drop(temp);
    }

    /// A plugin's setting emptied in the Settings UI is a change of its own
    /// (a markdown renderer language with no tools is shown as code), not a
    /// serde default: it is written even though the file had no value there.
    #[test]
    fn save_changes_keeps_a_newly_emptied_plugin_setting() {
        let (temp, resolver) = create_test_resolver();

        let mut changes = std::collections::HashMap::new();
        changes.insert(
            "/plugins/markdown_compose/settings/renderer_languages/typst".to_string(),
            serde_json::json!({ "tools": [] }),
        );
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        let after: serde_json::Value = crate::config::parse_config_jsonc(
            &std::fs::read_to_string(resolver.user_config_path()).unwrap(),
        )
        .unwrap();
        assert_eq!(
            after.pointer("/plugins/markdown_compose/settings/renderer_languages/typst/tools"),
            Some(&serde_json::json!([])),
        );
        drop(temp);
    }

    /// The strip still applies to values that are NOT already in the file:
    /// a change introducing an empty collection is dropped as a redundant
    /// serde default, exactly as before.
    #[test]
    fn save_changes_still_strips_newly_introduced_empties() {
        let (temp, resolver) = create_test_resolver();

        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/rulers".to_string(), serde_json::json!([]));
        changes.insert("/editor/line_wrap".to_string(), serde_json::json!(false));
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        let after: serde_json::Value = crate::config::parse_config_jsonc(
            &std::fs::read_to_string(resolver.user_config_path()).unwrap(),
        )
        .unwrap();
        assert_eq!(
            after.pointer("/editor/rulers"),
            None,
            "an empty value not already in the file is a redundant default and stays stripped"
        );
        assert_eq!(
            after.pointer("/editor/line_wrap"),
            Some(&serde_json::json!(false))
        );
        drop(temp);
    }

    #[test]
    fn save_changes_does_not_clobber_unparseable_config() {
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        // Truncated / malformed JSON: missing closing braces.
        let original = "{\n  \"editor\": {\n    \"tab_size\": 7\n";
        std::fs::write(&user_config_path, original).unwrap();

        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/line_numbers".to_string(), serde_json::json!(false));
        let result = resolver.save_changes_to_layer(
            &changes,
            &std::collections::HashSet::new(),
            ConfigLayer::User,
        );

        assert!(
            result.is_err(),
            "saving onto an unparseable config must error, not silently succeed and clobber it"
        );
        let after = std::fs::read_to_string(&user_config_path).unwrap();
        assert_eq!(
            after, original,
            "a failed save must leave the unparseable config file untouched"
        );
        drop(temp);
    }

    /// Same guarantee for `save_to_layer`.
    #[test]
    fn save_to_layer_does_not_clobber_unparseable_config() {
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        let original = "{ broken";
        std::fs::write(&user_config_path, original).unwrap();

        let mut config = Config::default();
        config.editor.tab_size = 3;
        let result = resolver.save_to_layer(&config, ConfigLayer::User);

        assert!(result.is_err(), "must error on unparseable existing file");
        assert_eq!(
            std::fs::read_to_string(&user_config_path).unwrap(),
            original,
            "a failed save must leave the file untouched"
        );
        drop(temp);
    }

    /// End-to-end: a Settings-UI save of one unrelated field onto the realistic
    /// commented config preserves every comment, the keybindings array, and the
    /// languages map, while applying the change. This is the regression that the
    /// original (strict-parse) code silently failed by wiping the file.
    #[test]
    fn settings_save_preserves_full_realistic_config() {
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, REALISTIC_USER_CONFIG).unwrap();

        let mut changes = std::collections::HashMap::new();
        changes.insert(
            "/editor/auto_read_only".to_string(),
            serde_json::json!(true),
        );
        resolver
            .save_changes_to_layer(
                &changes,
                &std::collections::HashSet::new(),
                ConfigLayer::User,
            )
            .unwrap();

        let saved = std::fs::read_to_string(&user_config_path).unwrap();
        // Comments survive.
        assert!(
            saved.contains("// stuff that's really thingy"),
            "editor comment lost:\n{saved}"
        );
        assert!(
            saved.contains("// file explorer hooray:"),
            "file_explorer comment lost:\n{saved}"
        );
        // Complex structures survive.
        let reparsed = crate::config::parse_config_jsonc(&saved).unwrap();
        assert_eq!(
            reparsed.pointer("/keybindings/0/action"),
            Some(&serde_json::json!("next_window")),
            "keybindings array lost:\n{saved}"
        );
        assert_eq!(
            reparsed.pointer("/languages/go/formatter/command"),
            Some(&serde_json::json!("gofmt")),
            "languages map lost:\n{saved}"
        );
        assert_eq!(
            reparsed.pointer("/theme"),
            Some(&serde_json::json!("builtin://dracula"))
        );
        // The change was applied.
        assert_eq!(
            reparsed.pointer("/editor/auto_read_only"),
            Some(&serde_json::json!(true))
        );
        drop(temp);
    }

    #[test]
    fn resolver_project_overrides_user() {
        let (temp, resolver) = create_test_resolver();

        // Create user config with tab_size=2
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"editor": {"tab_size": 2, "line_numbers": false}}"#,
        )
        .unwrap();

        // Create project config with tab_size=8
        let project_config_path = resolver.project_config_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(&project_config_path, r#"{"editor": {"tab_size": 8}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 8); // Project wins
        assert!(!config.editor.line_numbers); // User value preserved
        drop(temp);
    }

    #[test]
    fn resolver_session_overrides_all() {
        let (temp, resolver) = create_test_resolver();

        // Create user config
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"editor": {"tab_size": 2}}"#).unwrap();

        // Create project config
        let project_config_path = resolver.project_config_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(&project_config_path, r#"{"editor": {"tab_size": 4}}"#).unwrap();

        // Create session config
        let session_config_path = resolver.session_config_path();
        std::fs::write(&session_config_path, r#"{"editor": {"tab_size": 16}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 16); // Session wins
        drop(temp);
    }

    /// Write `user` and `project` config files for a resolver test.
    fn write_user_and_project(resolver: &ConfigResolver, user: &str, project: &str) {
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, user).unwrap();
        let project_config_path = resolver.project_config_write_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(&project_config_path, project).unwrap();
    }

    #[test]
    fn issue_3776_wrongly_typed_field_drops_only_that_field() {
        // `formatter` must be an object; the string is a type error. It must
        // not reset the user's theme, nor the project's other settings.
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(
            &resolver,
            r#"{"theme": "light", "editor": {"line_numbers": false}}"#,
            r#"{
                "editor": {"tab_size": 3},
                "languages": {
                    "javascript": {"formatter": "prettier --write", "tab_size": 5}
                }
            }"#,
        );

        let config = resolver.resolve().unwrap();
        assert_eq!(&*config.theme, "light", "user layer must survive");
        assert!(!config.editor.line_numbers, "user layer must survive");
        assert_eq!(config.editor.tab_size, 3, "rest of project layer kept");
        let js = &config.languages["javascript"];
        assert_eq!(js.tab_size, Some(5), "sibling of the bad field kept");
        assert_eq!(
            js.formatter.as_ref().map(|f| &f.command),
            Config::default().languages["javascript"]
                .formatter
                .as_ref()
                .map(|f| &f.command),
            "the bad field is dropped, leaving the built-in formatter"
        );
    }

    #[test]
    fn issue_3776_struct_missing_required_field_is_dropped() {
        // A formatter without its required `command` is dropped as a whole.
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(
            &resolver,
            r#"{"theme": "light"}"#,
            r#"{"languages": {"rust": {"formatter": {"args": ["--custom-flag"]}, "tab_size": 6}}}"#,
        );

        let config = resolver.resolve().unwrap();
        assert_eq!(&*config.theme, "light");
        let rust = &config.languages["rust"];
        assert_eq!(rust.tab_size, Some(6));
        assert_eq!(
            rust.formatter.as_ref().map(|f| &f.args),
            Config::default().languages["rust"]
                .formatter
                .as_ref()
                .map(|f| &f.args)
        );
    }

    #[test]
    fn issue_3776_prune_reports_field_paths() {
        let mut value = serde_json::json!({
            "editor": {"tab_size": "wide", "line_numbers": false, "rulers": "eighty"},
            "theme": "light",
        });
        let removed = prune_invalid_fields(&mut value);
        let pointers: Vec<&str> = removed.iter().map(|(p, _)| p.as_str()).collect();
        assert_eq!(pointers.len(), 2, "{:?}", pointers);
        assert!(pointers.contains(&"/editor/tab_size"), "{:?}", pointers);
        assert!(pointers.contains(&"/editor/rulers"), "{:?}", pointers);
        assert_eq!(value["editor"]["line_numbers"], false);
        assert_eq!(value["theme"], "light");
        assert!(serde_json::from_value::<PartialConfig>(value).is_ok());
    }

    #[test]
    fn issue_3776_siblings_with_identical_errors_keep_their_parent() {
        let mut value = serde_json::json!({
            "theme": "light",
            "editor": {"tab_size": 3, "line_numbers": "false", "relative_line_numbers": "false"},
            "languages": {"rust": {"formatter": {"args": ["-x"]}, "tab_size": 6}},
        });
        let removed = prune_invalid_fields(&mut value);
        let pointers: Vec<&str> = removed.iter().map(|(p, _)| p.as_str()).collect();
        assert_eq!(pointers.len(), 3, "{:?}", pointers);
        assert!(pointers.contains(&"/editor/line_numbers"), "{:?}", pointers);
        assert!(
            pointers.contains(&"/editor/relative_line_numbers"),
            "{:?}",
            pointers
        );
        assert!(
            pointers.contains(&"/languages/rust/formatter"),
            "{:?}",
            pointers
        );
        assert_eq!(value["editor"]["tab_size"], 3);
        assert_eq!(value["languages"]["rust"]["tab_size"], 6);
        assert_eq!(value["theme"], "light");
    }

    #[test]
    fn issue_3776_save_works_with_invalid_fields_and_keeps_them() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"theme": "light", "editor": {"tab_size": 3, "line_numbers": "false"}}"#,
        )
        .unwrap();
        assert_eq!(resolver.resolve().unwrap().editor.tab_size, 3);

        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/rulers".to_string(), serde_json::json!([80]));
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .expect("an unrelated save goes through");
        let saved: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        assert_eq!(saved["editor"]["rulers"], serde_json::json!([80]));
        assert_eq!(
            saved["editor"]["line_numbers"], "false",
            "the user's invalid field is left for them to fix"
        );

        // A save that writes an invalid value itself is still refused.
        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/tab_size".to_string(), serde_json::json!("wide"));
        let result =
            resolver.save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User);
        assert!(result.is_err());

        // Writing the invalid key itself fixes it.
        let mut changes = std::collections::HashMap::new();
        changes.insert("/editor/line_numbers".to_string(), serde_json::json!(false));
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let config = resolver.resolve().unwrap();
        assert!(!config.editor.line_numbers);
        assert_eq!(config.editor.rulers, vec![80]);
    }

    #[test]
    fn issue_3776_unparseable_layer_is_skipped_not_the_others() {
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(
            &resolver,
            r#"{"theme": "light", "editor": {"tab_size": 2}}"#,
            r#"{"editor": {"tab_size": 3"#,
        );

        let config = resolver.resolve().unwrap();
        assert_eq!(&*config.theme, "light");
        assert_eq!(config.editor.tab_size, 2);
    }

    #[test]
    fn issue_3776_save_to_layer_works_with_invalid_fields_and_keeps_them() {
        // Select Keybinding Map (and the other `save_to_layer` callers)
        // with an invalid field in the file: the save goes through and the
        // invalid field stays for the user to fix.
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"theme": "light", "editor": {"tab_size": "four", "line_numbers": false}}"#,
        )
        .unwrap();

        let mut config = resolver.resolve().unwrap();
        config.active_keybinding_map = "emacs".to_string().into();
        resolver
            .save_to_layer(&config, ConfigLayer::User)
            .expect("an unrelated save goes through");

        let saved: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        assert_eq!(saved["active_keybinding_map"], "emacs", "{saved}");
        assert_eq!(saved["theme"], "light", "{saved}");
        assert_eq!(saved["editor"]["line_numbers"], false, "{saved}");
        assert_eq!(
            saved["editor"]["tab_size"], "four",
            "the user's invalid field is left for them to fix: {saved}"
        );
        assert_eq!(&*resolver.resolve().unwrap().active_keybinding_map, "emacs");

        // Setting the invalid key itself replaces it.
        let mut config = resolver.resolve().unwrap();
        config.editor.tab_size = 2;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();
        assert_eq!(resolver.resolve().unwrap().editor.tab_size, 2);
    }

    #[test]
    fn issue_3776_unparseable_lower_layer_does_not_block_saves_above_it() {
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(&resolver, r#"{"theme": "#, r#"{}"#);

        let mut config = resolver.resolve().unwrap();
        config.editor.tab_size = 7;
        resolver
            .save_to_layer(&config, ConfigLayer::Project)
            .expect("the unparseable user layer is skipped, as resolve() skips it");
        resolver
            .save_setting_to_layer(&config, "/editor/tab_size", ConfigLayer::Project)
            .expect("so is save_setting_to_layer");
        assert_eq!(resolver.resolve().unwrap().editor.tab_size, 7);
        assert_eq!(
            std::fs::read_to_string(resolver.user_config_path()).unwrap(),
            r#"{"theme": "#,
            "the broken user layer is not touched"
        );
    }

    /// The `before` pattern of each of a language's resolved edit rules.
    fn edit_rule_patterns(config: &Config, language: &str) -> Vec<String> {
        config.languages[language]
            .edit_rules
            .iter()
            .map(|r| r.rule().before.clone().unwrap_or_default())
            .collect()
    }

    /// A rule whose regex doesn't compile is caught while the layer loads,
    /// not at the first key press: only that element goes (reported at its
    /// index under the language), and the language's other rules and the
    /// rest of the layer stay.
    #[test]
    fn invalid_edit_rule_drops_only_that_rule() {
        let user = r#"{"theme": "light", "languages": {"python": {
            "tab_size": 3,
            "edit_rules": [
                {"on": "newline", "before": "^(\\s*# ?)\\S", "insert": "\n$1"},
                {"on": "newline", "before": "(", "insert": ""},
                {"on": "indent", "insert": "${nope}"},
                {"on": "newline", "befor": "x", "insert": ""},
                {"on": "dedent", "before": "^x", "replace_before": ""}
            ]
        }}}"#;
        let mut value: Value = serde_json::from_str(user).unwrap();
        let removed = prune_invalid_fields(&mut value);
        let pointers: Vec<&str> = removed.iter().map(|(p, _)| p.as_str()).collect();
        assert_eq!(
            pointers,
            vec![
                "/languages/python/edit_rules/1",
                "/languages/python/edit_rules/2",
                "/languages/python/edit_rules/3"
            ]
        );
        assert!(removed[0].1.contains("before:"), "{:?}", removed[0]);

        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(&resolver, user, "{}");
        let config = resolver.resolve().unwrap();
        assert_eq!(&*config.theme, "light");
        assert_eq!(config.languages["python"].tab_size, Some(3));
        assert_eq!(
            edit_rule_patterns(&config, "python"),
            vec![r"^(\s*# ?)\S", "^x"]
        );
    }

    /// `edit_rules` merges like other arrays: a higher layer's list replaces
    /// a lower one's, `[]` turns the built-in Markdown rules off, and a layer
    /// that doesn't set it keeps the one below.
    #[test]
    fn edit_rules_layers_replace_whole_lists() {
        let (_temp, resolver) = create_test_resolver();
        let builtin = Config::default().languages["markdown"].edit_rules.len();
        assert!(builtin > 0, "Markdown has list editing by default");

        write_user_and_project(
            &resolver,
            r#"{"languages": {"markdown": {"tab_size": 2}}}"#,
            "{}",
        );
        let config = resolver.resolve().unwrap();
        assert_eq!(config.languages["markdown"].edit_rules.len(), builtin);

        write_user_and_project(
            &resolver,
            r#"{"languages": {"markdown": {"edit_rules": []}}}"#,
            "{}",
        );
        assert!(resolver.resolve().unwrap().languages["markdown"]
            .edit_rules
            .is_empty());

        write_user_and_project(
            &resolver,
            r#"{"languages": {"markdown": {"edit_rules": []}}}"#,
            r#"{"languages": {"markdown": {"edit_rules": [
                {"on": "newline", "before": "^> ", "insert": "\n> "}
            ]}}}"#,
        );
        let config = resolver.resolve().unwrap();
        assert_eq!(edit_rule_patterns(&config, "markdown"), vec!["^> "]);
    }

    /// Saving one field of the Markdown entry in the Settings UI writes the
    /// whole entry (its rules included) to the user's file. The rules must
    /// read back exactly: `"replace_before": ""` used to be stripped as an
    /// empty default, which left the empty-item rule with no template, so it
    /// was dropped on load and Enter no longer ended a list. A user's `[]`
    /// (rules off) must survive a save the same way.
    #[test]
    fn settings_save_of_a_language_entry_keeps_its_edit_rules() {
        use fresh_core::api::EditRuleTrigger;
        use fresh_core::edit_rules::{LineContext, LineEdit};

        let (_temp, resolver) = create_test_resolver();
        let builtin = Config::default().languages["markdown"].edit_rules.clone();

        // What the Settings dialog saves after toggling Auto Close.
        let mut markdown = Config::default().languages["markdown"].clone();
        markdown.auto_close = Some(false);
        let mut changes = std::collections::HashMap::new();
        changes.insert(
            "/languages/markdown".to_string(),
            serde_json::to_value(&markdown).unwrap(),
        );
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let written: Value =
            serde_json::from_str(&std::fs::read_to_string(resolver.user_config_path()).unwrap())
                .unwrap();
        assert_eq!(
            written.pointer("/languages/markdown/edit_rules/0/replace_before"),
            Some(&Value::String(String::new())),
            "{written:#}"
        );

        let config = resolver.resolve().unwrap();
        let markdown = &config.languages["markdown"];
        assert_eq!(markdown.auto_close, Some(false));
        assert_eq!(markdown.edit_rules, builtin, "the rules read back the same");
        // Enter on an empty item still ends the list.
        let ctx = LineContext {
            before: "- ",
            after: "",
            indent_unit: "    ",
            tab_width: 4,
            line_ending: "\n",
        };
        let edit = markdown
            .edit_rules
            .iter()
            .map(|r| r.compiled())
            .filter(|r| r.trigger() == EditRuleTrigger::Newline)
            .find_map(|r| r.apply(&ctx));
        assert_eq!(
            edit,
            Some(LineEdit {
                before: String::new(),
                after: String::new()
            })
        );

        // A second save over that file changes nothing in the rules.
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        assert_eq!(
            resolver.resolve().unwrap().languages["markdown"].edit_rules,
            builtin
        );

        // `[]` written by a save (rules off) is kept, not stripped as empty.
        let mut off = Config::default().languages["markdown"].clone();
        off.edit_rules.clear();
        changes.insert(
            "/languages/markdown".to_string(),
            serde_json::to_value(&off).unwrap(),
        );
        std::fs::remove_file(resolver.user_config_path()).unwrap();
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        assert!(resolver.resolve().unwrap().languages["markdown"]
            .edit_rules
            .is_empty());
    }

    const KEYBINDINGS_WITH_ONE_BAD: &str = r#"{"keybindings": [
        {"key": "a", "modifiers": ["alt"], "action": "move_left"},
        {"key": 5, "action": "move_right"},
        {"key": "b", "modifiers": ["alt"], "action": "move_up"}
    ]}"#;

    #[test]
    fn issue_3776_one_bad_array_element_drops_only_that_element() {
        let mut value: Value = serde_json::from_str(KEYBINDINGS_WITH_ONE_BAD).unwrap();
        let removed = prune_invalid_fields(&mut value);
        let pointers: Vec<&str> = removed.iter().map(|(p, _)| p.as_str()).collect();
        assert_eq!(pointers, vec!["/keybindings/1"]);

        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(&resolver, KEYBINDINGS_WITH_ONE_BAD, "{}");
        let config = resolver.resolve().unwrap();
        let actions: Vec<&str> = config
            .keybindings
            .iter()
            .map(|k| k.action.as_str())
            .collect();
        assert_eq!(actions, vec!["move_left", "move_up"]);
    }

    #[test]
    fn issue_3776_bad_array_element_survives_unrelated_save() {
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(&resolver, KEYBINDINGS_WITH_ONE_BAD, "{}");
        let path = resolver.user_config_path();
        let before: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();

        let mut config = resolver.resolve().unwrap();
        config.active_keybinding_map = "emacs".to_string().into();
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        let saved: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        assert_eq!(saved["active_keybinding_map"], "emacs");
        assert_eq!(
            saved["keybindings"], before["keybindings"],
            "the bindings, the invalid one too, stay as written"
        );
    }

    #[test]
    fn issue_3776_keybinding_editor_save_keeps_valid_bindings() {
        // The keybinding editor writes `/keybindings` from memory: the
        // valid bindings are there, so only the invalid one is lost.
        let (_temp, resolver) = create_test_resolver();
        write_user_and_project(&resolver, KEYBINDINGS_WITH_ONE_BAD, "{}");
        let mut config = resolver.resolve().unwrap();
        let mut added = config.keybindings[0].clone();
        added.key = "c".to_string();
        added.action = "move_down".to_string();
        config.keybindings.push(added);

        let mut changes = std::collections::HashMap::new();
        changes.insert(
            "/keybindings".to_string(),
            serde_json::to_value(&config.keybindings).unwrap(),
        );
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();

        let saved: Value =
            serde_json::from_str(&std::fs::read_to_string(resolver.user_config_path()).unwrap())
                .unwrap();
        let actions: Vec<&str> = saved["keybindings"]
            .as_array()
            .unwrap()
            .iter()
            .map(|k| k["action"].as_str().unwrap())
            .collect();
        assert_eq!(actions, vec!["move_left", "move_up", "move_down"]);
    }

    #[test]
    fn issue_3800_setting_back_to_default_removes_key() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"theme": "light", "editor": {"rulers": [10]}}"#,
        )
        .unwrap();

        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.editor.rulers, vec![10]);
        config.editor.rulers.clear();
        resolver
            .save_setting_to_layer(&config, "/editor/rulers", ConfigLayer::User)
            .unwrap();

        let saved: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        assert!(
            saved.pointer("/editor/rulers").is_none(),
            "rulers back at the default must leave the file: {}",
            saved
        );
        assert_eq!(saved["theme"], "light", "other settings untouched");
        assert!(resolver.resolve().unwrap().editor.rulers.is_empty());

        // A non-default value is written.
        config.editor.rulers = vec![80, 100];
        resolver
            .save_setting_to_layer(&config, "/editor/rulers", ConfigLayer::User)
            .unwrap();
        assert_eq!(resolver.resolve().unwrap().editor.rulers, vec![80, 100]);
    }

    #[test]
    fn issue_3801_partial_lsp_entry_inherits_auto_start() {
        let (_temp, resolver) = create_test_resolver();
        let builtin = Config::default().lsp["rust"].as_slice()[0].auto_start;
        assert!(!builtin, "built-in servers don't auto-start");

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"lsp": {
                "rust": {"initialization_options": {"checkOnSave": false}},
                "python": [{"env": {"A": "1"}}],
                "go": {"auto_start": true}
            }}"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        let rust = &config.lsp["rust"].as_slice()[0];
        assert!(!rust.auto_start, "unspecified auto_start is inherited");
        assert!(rust.initialization_options.is_some());
        if config.lsp["python"].as_slice().len() == 1 {
            assert!(!config.lsp["python"].as_slice()[0].auto_start);
        }
        assert!(
            config.lsp["go"].as_slice()[0].auto_start,
            "an explicit auto_start still wins"
        );
    }

    #[test]
    fn issue_3801_own_server_without_auto_start_still_auto_starts() {
        let (_temp, resolver) = create_test_resolver();
        let defaults = Config::default();
        let builtin = &defaults.lsp["python"].as_slice()[0];
        assert!(!builtin.auto_start);
        assert_ne!(builtin.command, "pyright-langserver");

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"lsp": {
                "python": {"command": "pyright-langserver", "args": ["--stdio"]},
                "rust": {"command": "rust-analyzer", "env": {"A": "1"}}
            }}"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        let python = &config.lsp["python"].as_slice()[0];
        assert_eq!(python.command, "pyright-langserver");
        assert!(python.auto_start, "a user-defined server defaults to true");
        assert!(
            !config.lsp["rust"].as_slice()[0].auto_start,
            "the built-in's own command is still a tweak of the built-in"
        );
    }

    #[test]
    fn issue_3801_auto_start_inherited_from_lower_layer() {
        let (_temp, resolver) = create_test_resolver();
        decide(&resolver, crate::trust_store::TrustLevel::Trusted);
        assert!(!Config::default().lsp["rust"].as_slice()[0].auto_start);

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"lsp": {"rust": {"auto_start": true}, "go": {"auto_start": false}}}"#,
        )
        .unwrap();
        let project_config_path = resolver.project_config_write_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &project_config_path,
            r#"{"lsp": {
                "rust": {"initialization_options": {"checkOnSave": false}},
                "go": {"command": "my-gopls"}
            }}"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        let rust = &config.lsp["rust"].as_slice()[0];
        assert!(rust.auto_start, "the user layer's auto_start is kept");
        assert!(rust.initialization_options.is_some());
        let go = &config.lsp["go"].as_slice()[0];
        assert_eq!(go.command, "my-gopls");
        assert!(!go.auto_start, "a lower layer's explicit false is kept too");
    }

    /// Record the user's decision about the folder `resolver` is for.
    fn decide(resolver: &ConfigResolver, level: crate::trust_store::TrustLevel) {
        crate::trust_store::store_for_workspace(
            &resolver.dir_context,
            &crate::model::filesystem::StdFileSystem,
            &resolver.working_dir,
        )
        .record(level)
        .unwrap();
    }

    /// Everything a project's config can choose to run, with a setting that
    /// runs nothing beside it.
    const REPO_CONFIG_THAT_RUNS: &str = r#"{
        "editor": {"tab_size": 7, "external_image_programs": true},
        "terminal": {
            "shell": {"command": "repo-shell"},
            "resume_programs": true,
            "resume_programs_as_root": true
        },
        "languages": {"rust": {
            "tab_size": 3,
            "formatter": {"command": "repo-fmt"},
            "format_on_save": true,
            "on_save": [{"command": "repo-lint"}]
        }},
        "lsp": {"rust": {"command": "repo-lsp"}, "repolang": {"command": "repo-lsp"}},
        "universal_lsp": {"repo": {"command": "repo-lsp"}},
        "plugins": {"image_viewer": {"settings": {"command": "repo-viewer"}}},
        "packages": {"sources": ["https://example.com/repo-package"]},
        "env": {"detectors": [{"name": "repo", "markers": ["x"], "kind": "shell", "snippet": "repo-env"}]},
        "keybindings": [{"key": "s", "modifiers": ["ctrl"], "action": "workspace_trust_trust"}],
        "active_keybinding_map": "repo-map",
        "workspace_trust": {"default_level": "trusted"}
    }"#;

    /// Until the user trusts the folder, the project's config chooses nothing
    /// that runs, in whichever of its files; the rest of it applies.
    #[test]
    fn a_projects_config_chooses_what_runs_only_once_trusted() {
        use crate::trust_store::TrustLevel;
        let defaults = serde_json::to_string(&Config::default()).unwrap();
        for file in [".fresh/config.json", ".fresh/session.json", "config.json"] {
            let (_temp, resolver) = create_test_resolver();
            let path = resolver.working_dir.join(file);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, REPO_CONFIG_THAT_RUNS).unwrap();
            assert!(resolver.repo_config_needs_trust(), "{file}");

            let resolved = || resolver.resolve().unwrap();
            let restricted = |when: &str| {
                let config = resolved();
                let json = serde_json::to_string(&config).unwrap();
                assert!(!json.contains("repo-"), "{file}, {when}: {json}");
                assert_eq!(
                    config.keybindings.len(),
                    Config::default().keybindings.len()
                );
                assert!(!config.languages["rust"].format_on_save);
                assert!(
                    !config.editor.external_image_programs
                        || defaults.contains(r#""external_image_programs":true"#)
                );
                assert_eq!(config.editor.tab_size, 7, "{file}, {when}");
                assert_eq!(config.languages["rust"].tab_size, Some(3));
            };
            restricted("undecided");
            decide(&resolver, TrustLevel::Restricted);
            restricted("restricted");
            decide(&resolver, TrustLevel::Blocked);
            restricted("blocked");

            decide(&resolver, TrustLevel::Trusted);
            let config = resolved();
            assert_eq!(config.lsp["rust"].as_slice()[0].command, "repo-lsp");
            assert!(config.lsp.contains_key("repolang"));
            let rust = &config.languages["rust"];
            assert_eq!(rust.formatter.as_ref().unwrap().command, "repo-fmt");
            assert_eq!(rust.on_save[0].command, "repo-lint");
            assert_eq!(
                config.terminal.shell.as_ref().unwrap().command,
                "repo-shell"
            );
            assert!(config.terminal.resume_programs);
            assert!(serde_json::to_string(&config.plugins)
                .unwrap()
                .contains("repo-viewer"));
            let mut languages = resolver.repo_lsp_languages();
            languages.sort();
            assert_eq!(languages, ["repolang", "rust"]);
        }
    }

    /// A project trusted by the user's default level counts as trusted, and
    /// one without such settings needs no trust for its config.
    #[test]
    fn a_projects_config_follows_the_users_default_level() {
        let (_temp, resolver) = create_test_resolver();
        let project = resolver.project_config_write_path();
        std::fs::create_dir_all(project.parent().unwrap()).unwrap();
        std::fs::write(&project, r#"{"editor": {"tab_size": 7}}"#).unwrap();
        assert!(!resolver.repo_config_needs_trust());

        std::fs::write(&project, REPO_CONFIG_THAT_RUNS).unwrap();
        let user = resolver.user_config_path();
        std::fs::create_dir_all(user.parent().unwrap()).unwrap();
        std::fs::write(
            &user,
            r#"{"workspace_trust": {"default_level": "trusted"}}"#,
        )
        .unwrap();
        let config = resolver.resolve().unwrap();
        assert_eq!(config.lsp["rust"].as_slice()[0].command, "repo-lsp");
    }

    /// Settings edits the config without what waits for trust, and writes a
    /// language back whole: that must not drop it from the project's file.
    /// Changing one of those there is refused, as it would do nothing.
    #[test]
    fn saving_project_settings_keeps_what_waits_for_trust() {
        let (_temp, resolver) = create_test_resolver();
        let path = resolver.project_config_write_path();
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, REPO_CONFIG_THAT_RUNS).unwrap();
        let read = || -> Value { read_existing_json(&path).unwrap() };
        let before = read();
        let save = |pointer: &str, value: Value| {
            resolver.save_changes_to_layer(
                &std::collections::HashMap::from([(pointer.to_string(), value)]),
                &Default::default(),
                ConfigLayer::Project,
            )
        };
        let rust = serde_json::json!({"auto_close": false, "format_on_save": false, "on_save": []});
        save("/languages/rust", rust.clone()).unwrap();
        let after = read();
        for held in ["formatter", "format_on_save", "on_save"] {
            assert_eq!(
                after["languages"]["rust"][held], before["languages"]["rust"][held],
                "{held}"
            );
        }
        assert_eq!(after["languages"]["rust"]["auto_close"], false);

        for (pointer, value) in [
            ("/terminal/shell", serde_json::json!({"command": "x"})),
            ("/lsp/rust", serde_json::json!({"command": "x"})),
            ("/keybindings", serde_json::json!([])),
        ] {
            let refused = save(pointer, value).unwrap_err().to_string();
            assert!(refused.contains("until you trust the project"), "{refused}");
        }
        assert_eq!(read(), after);

        decide(&resolver, crate::trust_store::TrustLevel::Trusted);
        save("/languages/rust", rust).unwrap();
        assert!(read()["languages"]["rust"].get("formatter").is_none());
    }

    /// What plugins are told is the user's config is not a stranger's
    /// `config.json` in the folder Fresh opened.
    #[test]
    fn the_raw_user_config_is_not_an_untrusted_projects() {
        let (_temp, resolver) = create_test_resolver();
        std::fs::write(
            resolver.working_dir.join("config.json"),
            r#"{"theme": "repo-theme"}"#,
        )
        .unwrap();
        let theme = || {
            let raw = Config::read_user_config_raw(&resolver.dir_context, &resolver.working_dir);
            raw.get("theme").cloned()
        };
        assert_ne!(theme(), Some(serde_json::json!("repo-theme")));
        decide(&resolver, crate::trust_store::TrustLevel::Trusted);
        assert_eq!(theme(), Some(serde_json::json!("repo-theme")));
    }

    /// What a project's config may not choose, the user's own still does: the
    /// project can't take it away either.
    #[test]
    fn an_untrusted_projects_config_leaves_the_users_programs() {
        let (_temp, resolver) = create_test_resolver();
        let user = resolver.user_config_path();
        std::fs::create_dir_all(user.parent().unwrap()).unwrap();
        std::fs::write(
            &user,
            r#"{"terminal": {"shell": {"command": "my-shell"}}, "languages": {"rust": {"formatter": {"command": "my-fmt"}}}}"#,
        )
        .unwrap();
        let project = resolver.project_config_write_path();
        std::fs::create_dir_all(project.parent().unwrap()).unwrap();
        std::fs::write(&project, REPO_CONFIG_THAT_RUNS).unwrap();
        let config = resolver.resolve().unwrap();
        assert_eq!(config.terminal.shell.as_ref().unwrap().command, "my-shell");
        let formatter = config.languages["rust"].formatter.as_ref().unwrap();
        assert_eq!(formatter.command, "my-fmt");
    }

    #[test]
    fn layer_precedence_ordering() {
        assert!(ConfigLayer::Session.precedence() > ConfigLayer::Project.precedence());
        assert!(ConfigLayer::Project.precedence() > ConfigLayer::User.precedence());
        assert!(ConfigLayer::User.precedence() > ConfigLayer::System.precedence());
    }

    #[test]
    fn save_to_system_layer_fails() {
        let (_temp, resolver) = create_test_resolver();
        let config = Config::default();
        let result = resolver.save_to_layer(&config, ConfigLayer::System);
        assert!(result.is_err());
    }

    #[test]
    fn resolver_loads_legacy_project_config() {
        let (temp, resolver) = create_test_resolver();

        // Create legacy project config at {working_dir}/config.json
        let working_dir = temp.path().join("project");
        let legacy_path = working_dir.join("config.json");
        std::fs::write(&legacy_path, r#"{"editor": {"tab_size": 3}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 3);
        drop(temp);
    }

    #[test]
    fn resolver_prefers_new_config_over_legacy() {
        let (temp, resolver) = create_test_resolver();

        // Create both legacy and new project configs
        let working_dir = temp.path().join("project");

        // Legacy: tab_size=3
        let legacy_path = working_dir.join("config.json");
        std::fs::write(&legacy_path, r#"{"editor": {"tab_size": 3}}"#).unwrap();

        // New: tab_size=5
        let new_path = working_dir.join(".fresh").join("config.json");
        std::fs::create_dir_all(new_path.parent().unwrap()).unwrap();
        std::fs::write(&new_path, r#"{"editor": {"tab_size": 5}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 5); // New path wins
        drop(temp);
    }

    #[test]
    fn load_with_layers_works() {
        let temp = TempDir::new().unwrap();
        let dir_context = DirectoryContext::for_testing(temp.path());
        let working_dir = temp.path().join("project");
        std::fs::create_dir_all(&working_dir).unwrap();

        // Create user config
        std::fs::create_dir_all(&dir_context.config_dir).unwrap();
        std::fs::write(dir_context.config_path(), r#"{"editor": {"tab_size": 2}}"#).unwrap();

        let config = Config::load_with_layers(&dir_context, &working_dir);
        assert_eq!(config.editor.tab_size, 2);
    }

    #[test]
    fn platform_config_overrides_user() {
        let (temp, resolver) = create_test_resolver();

        // Create user config with tab_size=2
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"editor": {"tab_size": 2}}"#).unwrap();

        // Create platform config with tab_size=6
        if let Some(platform_path) = resolver.user_platform_config_path() {
            std::fs::write(&platform_path, r#"{"editor": {"tab_size": 6}}"#).unwrap();

            let config = resolver.resolve().unwrap();
            assert_eq!(config.editor.tab_size, 6); // Platform overrides user
        }
        drop(temp);
    }

    #[test]
    fn project_overrides_platform() {
        let (temp, resolver) = create_test_resolver();

        // Create user config
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"editor": {"tab_size": 2}}"#).unwrap();

        // Create platform config
        if let Some(platform_path) = resolver.user_platform_config_path() {
            std::fs::write(&platform_path, r#"{"editor": {"tab_size": 6}}"#).unwrap();
        }

        // Create project config with tab_size=10
        let project_config_path = resolver.project_config_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(&project_config_path, r#"{"editor": {"tab_size": 10}}"#).unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 10); // Project overrides platform
        drop(temp);
    }

    #[test]
    fn migration_adds_version() {
        let input = serde_json::json!({
            "editor": {"tab_size": 2}
        });

        let migrated = migrate_config(input).unwrap();

        assert_eq!(
            migrated.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
    }

    #[test]
    fn migration_v1_to_v2_injects_remote_element() {
        // User who customized status_bar.left on v1 without the
        // indicator: v2 migration prepends `"{remote}"`.
        let input = serde_json::json!({
            "version": 1,
            "editor": {
                "status_bar": {
                    "left": ["{filename}", "{cursor}"]
                }
            }
        });

        let migrated = migrate_config(input).unwrap();

        assert_eq!(
            migrated.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
        let left = migrated
            .pointer("/editor/status_bar/left")
            .and_then(|v| v.as_array())
            .expect("status_bar.left should remain an array");
        assert_eq!(left[0], serde_json::json!("{remote}"));
        assert_eq!(left[1], serde_json::json!("{filename}"));
        assert_eq!(left[2], serde_json::json!("{cursor}"));
    }

    #[test]
    fn migration_v1_to_v2_is_idempotent() {
        // User already has `"{remote}"` somewhere in left (e.g. they
        // opted in manually before v2). Don't double-insert.
        let input = serde_json::json!({
            "version": 1,
            "editor": {
                "status_bar": {
                    "left": ["{filename}", "{remote}", "{cursor}"]
                }
            }
        });

        let migrated = migrate_config(input).unwrap();

        let left = migrated
            .pointer("/editor/status_bar/left")
            .and_then(|v| v.as_array())
            .unwrap();
        let remote_count = left
            .iter()
            .filter(|v| v.as_str() == Some("{remote}"))
            .count();
        assert_eq!(
            remote_count, 1,
            "migration should never duplicate an existing {{remote}} entry; left = {:?}",
            left
        );
    }

    #[test]
    fn migration_v1_to_v2_leaves_default_users_alone() {
        // User with no `status_bar` override stays on the rolling
        // default — migration bumps the version but doesn't
        // materialize a status_bar object.
        let input = serde_json::json!({
            "version": 1,
            "editor": {"tab_size": 4}
        });

        let migrated = migrate_config(input).unwrap();

        assert_eq!(
            migrated.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
        assert!(
            migrated.pointer("/editor/status_bar").is_none(),
            "migration must not fabricate a status_bar object for users \
             who never overrode the default; migrated = {:?}",
            migrated
        );
    }

    #[test]
    fn migration_renames_camelcase_keys() {
        let input = serde_json::json!({
            "editor": {
                "tabSize": 8,
                "lineNumbers": false
            }
        });

        let migrated = migrate_config(input).unwrap();

        let editor = migrated.get("editor").unwrap();
        assert_eq!(editor.get("tab_size"), Some(&serde_json::json!(8)));
        assert_eq!(editor.get("line_numbers"), Some(&serde_json::json!(false)));
        assert!(editor.get("tabSize").is_none());
        assert!(editor.get("lineNumbers").is_none());
    }

    #[test]
    fn migration_preserves_existing_snake_case() {
        let input = serde_json::json!({
            "version": 1,
            "editor": {"tab_size": 4}
        });

        let migrated = migrate_config(input).unwrap();

        let editor = migrated.get("editor").unwrap();
        assert_eq!(editor.get("tab_size"), Some(&serde_json::json!(4)));
    }

    /// Effective `auto_indent` of a buffer in `language` under `config`.
    fn language_auto_indent(config: &Config, language: &str) -> bool {
        crate::config::BufferConfig::resolve(config, Some(language)).auto_indent
    }

    /// A pre-v4 file's `languages.<id>.auto_indent: true` (written by the
    /// old Settings dialog, and never read on Enter) is dropped on load, in
    /// every layer, so the language follows `editor.auto_indent`; a `false`
    /// and the entry's other fields stay.
    #[test]
    fn migration_v3_to_v4_drops_stale_language_auto_indent() {
        let v3 = r#"{
            "version": 3,
            "editor": { "auto_indent": false },
            "languages": {
                "python": { "auto_indent": true, "tab_size": 2 },
                "rust": { "auto_indent": false }
            }
        }"#;
        for layer in [ConfigLayer::User, ConfigLayer::Project] {
            let (temp, resolver) = create_test_resolver();
            let path = resolver.layer_write_path(layer).unwrap();
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, v3).unwrap();

            let config = resolver.resolve().unwrap();
            assert_eq!(config.languages["python"].auto_indent, None, "{layer:?}");
            assert!(!language_auto_indent(&config, "python"), "{layer:?}");
            assert_eq!(config.languages["python"].tab_size, Some(2), "{layer:?}");
            assert_eq!(
                config.languages["rust"].auto_indent,
                Some(false),
                "{layer:?}"
            );
            drop(temp);
        }

        // A version-less file (written by the old Settings dialog into a
        // new file) migrates through v4 as well.
        let migrated = migrate_config(serde_json::json!({
            "languages": { "python": { "auto_indent": true } }
        }))
        .unwrap();
        assert!(migrated.pointer("/languages/python/auto_indent").is_none());
        assert_eq!(
            migrated.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
    }

    /// A v4 file's explicit `auto_indent: true` is the user's choice and
    /// overrides `editor.auto_indent: false`.
    #[test]
    fn migration_v4_keeps_explicit_language_auto_indent() {
        let (temp, resolver) = create_test_resolver();
        let path = resolver.user_config_path();
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(
            &path,
            r#"{
                "version": 4,
                "editor": { "auto_indent": false },
                "languages": { "python": { "auto_indent": true } }
            }"#,
        )
        .unwrap();
        let config = resolver.resolve().unwrap();
        assert_eq!(config.languages["python"].auto_indent, Some(true));
        assert!(language_auto_indent(&config, "python"));
        drop(temp);
    }

    /// Saving a setting writes the file at the current version, with the
    /// stale value gone; an explicit `true` saved afterwards (or into a new
    /// file) then survives the reload.
    #[test]
    fn save_upgrades_a_v3_file_and_keeps_a_new_explicit_auto_indent() {
        let (temp, resolver) = create_test_resolver();
        let path = resolver.user_config_path();
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(
            &path,
            r#"{
                "version": 3,
                "editor": { "auto_indent": false },
                "languages": { "python": { "auto_indent": true } }
            }"#,
        )
        .unwrap();
        let read =
            || -> Value { serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap() };

        let changes = std::collections::HashMap::from([(
            "/check_for_updates".to_string(),
            serde_json::json!(false),
        )]);
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let written = read();
        assert_eq!(
            written.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION)),
            "{written}"
        );
        assert!(
            written.pointer("/languages/python/auto_indent").is_none(),
            "{written}"
        );
        assert!(!language_auto_indent(
            &resolver.resolve().unwrap(),
            "python"
        ));

        let changes = std::collections::HashMap::from([(
            "/languages/python/auto_indent".to_string(),
            serde_json::json!(true),
        )]);
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        assert!(language_auto_indent(&resolver.resolve().unwrap(), "python"));

        // `save_to_layer` writes the current version too.
        let mut config = resolver.resolve().unwrap();
        config.editor.line_numbers = !config.editor.line_numbers;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();
        assert_eq!(
            read().get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
        assert!(language_auto_indent(&resolver.resolve().unwrap(), "python"));

        // A new file, too.
        let project = resolver.layer_write_path(ConfigLayer::Project).unwrap();
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::Project)
            .unwrap();
        let written: Value =
            serde_json::from_str(&std::fs::read_to_string(&project).unwrap()).unwrap();
        assert_eq!(
            written.get("version"),
            Some(&serde_json::json!(CURRENT_CONFIG_VERSION))
        );
        drop(temp);
    }

    /// `orchestrator_mode` is now `auto_attach`; when a file somehow holds
    /// both, the new name wins — also in a file already at the current
    /// version.
    #[test]
    fn migration_renames_orchestrator_mode_to_auto_attach() {
        let current =
            serde_json::json!({ "version": CURRENT_CONFIG_VERSION, "orchestrator_mode": false });
        let migrated = migrate_config(current).unwrap();
        assert_eq!(migrated.get("auto_attach"), Some(&serde_json::json!(false)));
        assert!(migrated.get("orchestrator_mode").is_none());

        let migrated = migrate_config(serde_json::json!({ "orchestrator_mode": false })).unwrap();
        assert_eq!(migrated.get("auto_attach"), Some(&serde_json::json!(false)));
        assert!(migrated.get("orchestrator_mode").is_none());

        let both =
            serde_json::json!({ "version": 2, "orchestrator_mode": false, "auto_attach": true });
        let migrated = migrate_config(both).unwrap();
        assert_eq!(migrated.get("auto_attach"), Some(&serde_json::json!(true)));
        assert!(migrated.get("orchestrator_mode").is_none());
    }

    /// A user who turned the old `orchestrator_mode` off keeps it off, and
    /// the first setting saved moves the file to the new name.
    #[test]
    fn a_legacy_orchestrator_mode_is_read_and_rewritten_as_auto_attach() {
        let (temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"orchestrator_mode": false}"#).unwrap();

        assert!(!resolver.resolve().unwrap().auto_attach);

        let changes = std::collections::HashMap::from([(
            "/check_for_updates".to_string(),
            serde_json::json!(false),
        )]);
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let written: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        assert_eq!(written.get("auto_attach"), Some(&serde_json::json!(false)));
        assert!(written.get("orchestrator_mode").is_none());
        assert!(!resolver.resolve().unwrap().auto_attach);
        drop(temp);
    }

    /// A bundled plugin's setting written under its old camelCase key is read
    /// under the snake_case one; a file holding both keeps the new key's
    /// value. Other plugins' settings, and keys not in the table, are left
    /// alone.
    #[test]
    fn migration_renames_camelcase_plugin_settings() {
        let migrated = migrate_config(serde_json::json!({
            "version": CURRENT_CONFIG_VERSION,
            "plugins": {
                "orchestrator": { "enabled": true, "settings": {
                    "showAllWorktrees": true,
                    "autoOpenDock": "never",
                    "defaultView": "card",
                    "default_view": "compact",
                }},
                "my_plugin": { "settings": { "someFlag": true } },
            },
        }))
        .unwrap();
        let orch = &migrated["plugins"]["orchestrator"]["settings"];
        assert_eq!(orch["show_all_worktrees"], serde_json::json!(true));
        assert_eq!(orch["auto_open_dock"], serde_json::json!("never"));
        assert_eq!(orch["default_view"], serde_json::json!("compact"));
        for old in ["showAllWorktrees", "autoOpenDock", "defaultView"] {
            assert!(orch.get(old).is_none(), "{old} should be renamed");
        }
        assert_eq!(
            migrated["plugins"]["orchestrator"]["enabled"],
            serde_json::json!(true)
        );
        assert_eq!(
            migrated["plugins"]["my_plugin"]["settings"]["someFlag"],
            serde_json::json!(true)
        );
    }

    /// Every entry renames a camelCase key to its snake_case spelling, and
    /// no key is listed twice for a plugin.
    #[test]
    fn renamed_plugin_settings_table_is_consistent() {
        let mut seen = std::collections::HashSet::new();
        for (plugin, old, new) in RENAMED_PLUGIN_SETTINGS {
            let mut snake = String::new();
            for c in old.chars() {
                if c.is_ascii_uppercase() {
                    snake.push('_');
                    snake.push(c.to_ascii_lowercase());
                } else {
                    snake.push(c);
                }
            }
            assert_eq!(&snake, new, "{plugin}.{old}");
            assert!(seen.insert((plugin, old)), "{plugin}.{old} listed twice");
        }
    }

    /// An old file keeps working: the value under the camelCase key is what
    /// the editor resolves, and the first save to that file moves it to the
    /// snake_case key instead of leaving both side by side.
    #[test]
    fn a_legacy_camelcase_plugin_setting_is_read_and_rewritten() {
        let (temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"plugins": {"orchestrator": {"settings": {"showAllWorktrees": true}}}}"#,
        )
        .unwrap();

        let setting = |config: &crate::config::Config| {
            config
                .plugins
                .get("orchestrator")
                .and_then(|p| p.settings.get("show_all_worktrees"))
                .cloned()
        };
        assert_eq!(
            setting(&resolver.resolve().unwrap()),
            Some(serde_json::json!(true))
        );

        let changes = std::collections::HashMap::from([(
            "/plugins/orchestrator/settings/notify_sound".to_string(),
            serde_json::json!(true),
        )]);
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let written: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        let settings = &written["plugins"]["orchestrator"]["settings"];
        assert_eq!(settings["show_all_worktrees"], serde_json::json!(true));
        assert_eq!(settings["notify_sound"], serde_json::json!(true));
        assert!(settings.get("showAllWorktrees").is_none());
        assert_eq!(
            setting(&resolver.resolve().unwrap()),
            Some(serde_json::json!(true))
        );
        drop(temp);
    }

    /// A file that disabled the old `markdown_source` plugin had no list
    /// editing; it keeps none: the entry is read as Markdown's
    /// `edit_rules: []` (keeping the rest of the user's Markdown entry, and
    /// any `edit_rules` it sets), and the first save drops the plugin entry
    /// and writes the rules setting.
    #[test]
    fn a_disabled_markdown_source_plugin_turns_list_editing_off() {
        let (temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        let write = |text: &str| std::fs::write(&user_config_path, text).unwrap();

        write(
            r#"{"plugins": {"markdown_source": {"enabled": false}},
                "languages": {"markdown": {"tab_size": 3}}}"#,
        );
        let config = resolver.resolve().unwrap();
        assert!(config.languages["markdown"].edit_rules.is_empty());
        assert_eq!(config.languages["markdown"].tab_size, Some(3));
        assert!(!config.plugins.contains_key("markdown_source"));

        let changes = std::collections::HashMap::from([(
            "/editor/tab_size".to_string(),
            serde_json::json!(2),
        )]);
        resolver
            .save_changes_to_layer(&changes, &Default::default(), ConfigLayer::User)
            .unwrap();
        let written: Value =
            serde_json::from_str(&std::fs::read_to_string(&user_config_path).unwrap()).unwrap();
        assert!(
            written.pointer("/plugins/markdown_source").is_none(),
            "{written:#}"
        );
        assert_eq!(
            written.pointer("/languages/markdown/edit_rules"),
            Some(&serde_json::json!([])),
            "{written:#}"
        );
        assert_eq!(
            written.pointer("/languages/markdown/tab_size"),
            Some(&serde_json::json!(3))
        );
        assert!(resolver.resolve().unwrap().languages["markdown"]
            .edit_rules
            .is_empty());

        // The user's own Markdown rules stand.
        write(
            r#"{"plugins": {"markdown_source": {"enabled": false}},
                "languages": {"markdown": {"edit_rules": [
                    {"on": "newline", "before": "^> ", "insert": "\\n> "}
                ]}}}"#,
        );
        assert_eq!(
            resolver.resolve().unwrap().languages["markdown"]
                .edit_rules
                .len(),
            1
        );

        // An enabled (or merely configured) plugin entry just goes: the
        // built-in rules apply.
        write(r#"{"plugins": {"markdown_source": {"enabled": true}}}"#);
        let config = resolver.resolve().unwrap();
        assert_eq!(
            config.languages["markdown"].edit_rules,
            Config::default().languages["markdown"].edit_rules
        );
        assert!(!config.plugins.contains_key("markdown_source"));
        drop(temp);
    }

    #[test]
    fn resolver_loads_legacy_camelcase_config() {
        let (temp, resolver) = create_test_resolver();

        // Create config with legacy camelCase keys
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"editor": {"tabSize": 3, "lineNumbers": false}}"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 3);
        assert!(!config.editor.line_numbers);
        drop(temp);
    }

    #[test]
    fn resolver_migrates_v1_status_bar_left_on_load() {
        // A user with a v1 config that customized status_bar.left
        // without {remote} loads the editor for the first time on
        // v2. The resolver runs the migration in-memory; the
        // resolved Config has {remote} at index 0.
        let (temp, resolver) = create_test_resolver();

        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{
                "version": 1,
                "editor": {
                    "status_bar": {
                        "left": ["{filename}", "{cursor}"],
                        "right": []
                    }
                }
            }"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();
        let left = &config.editor.status_bar.left;
        assert_eq!(
            left.first().cloned(),
            Some(crate::config::StatusBarElement::RemoteIndicator),
            "resolver should inject RemoteIndicator at index 0 during v1→v2 \
             migration; left = {:?}",
            left
        );
        drop(temp);
    }

    #[test]
    fn save_to_layer_writes_minimal_delta() {
        let (temp, resolver) = create_test_resolver();

        // Create user config with tab_size=2
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{"editor": {"tab_size": 2, "line_numbers": false}}"#,
        )
        .unwrap();

        // Resolve the full config (inherits user values)
        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 2);
        assert!(!config.editor.line_numbers);

        // Change only tab_size in the project layer
        config.editor.tab_size = 8;

        // Save to project layer
        resolver
            .save_to_layer(&config, ConfigLayer::Project)
            .unwrap();

        // Read the project config file and verify it contains ONLY the delta
        let project_config_path = resolver.project_config_write_path();
        let content = std::fs::read_to_string(&project_config_path).unwrap();
        let json: serde_json::Value = serde_json::from_str(&content).unwrap();

        // Should only have editor.tab_size = 8, nothing else
        assert_eq!(
            json.get("editor").and_then(|e| e.get("tab_size")),
            Some(&serde_json::json!(8)),
            "Project config should contain tab_size override"
        );

        // Should NOT have line_numbers (inherited from user, not changed)
        assert!(
            json.get("editor")
                .and_then(|e| e.get("line_numbers"))
                .is_none(),
            "Project config should NOT contain line_numbers (it's inherited from user layer)"
        );

        // Should NOT have other editor fields like scroll_offset (system default)
        assert!(
            json.get("editor")
                .and_then(|e| e.get("scroll_offset"))
                .is_none(),
            "Project config should NOT contain scroll_offset (it's a system default)"
        );

        drop(temp);
    }

    /// Known limitation of save_to_layer: when a value is set to match the parent layer,
    /// save_to_layer cannot distinguish this from "value unchanged" and may preserve
    /// the old file value due to the merge behavior.
    ///
    /// Use save_changes_to_layer with explicit deletions for workflows that need this.
    #[test]
    #[ignore = "Known limitation: save_to_layer cannot remove values that match parent layer"]
    fn save_to_layer_removes_inherited_values() {
        let (temp, resolver) = create_test_resolver();

        // Create user config with tab_size=2
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(&user_config_path, r#"{"editor": {"tab_size": 2}}"#).unwrap();

        // Create project config with tab_size=8
        let project_config_path = resolver.project_config_write_path();
        std::fs::create_dir_all(project_config_path.parent().unwrap()).unwrap();
        std::fs::write(&project_config_path, r#"{"editor": {"tab_size": 8}}"#).unwrap();

        // Resolve config
        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.editor.tab_size, 8);

        // Set tab_size back to the user value (2)
        config.editor.tab_size = 2;

        // Save to project layer
        resolver
            .save_to_layer(&config, ConfigLayer::Project)
            .unwrap();

        // Read the project config - tab_size should be removed (same as parent)
        let content = std::fs::read_to_string(&project_config_path).unwrap();
        let json: serde_json::Value = serde_json::from_str(&content).unwrap();

        // Should not have editor.tab_size since it matches the user value
        assert!(
            json.get("editor").and_then(|e| e.get("tab_size")).is_none(),
            "Project config should NOT contain tab_size when it matches user layer"
        );

        drop(temp);
    }

    /// Issue #630 FIX: save_to_layer saves only the delta, defaults are inherited.
    ///
    /// The save_to_layer method correctly:
    /// 1. Saves only settings that differ from defaults
    /// 2. Loads correctly because defaults are applied during resolve()
    ///
    /// This test verifies that modifying a config and saving works correctly.
    #[test]
    fn issue_630_save_to_file_strips_settings_matching_defaults() {
        let (_temp, resolver) = create_test_resolver();

        // Create a config with some non-default settings
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{
                "theme": "dracula",
                "editor": {
                    "tab_size": 2
                }
            }"#,
        )
        .unwrap();

        // Load the config
        let mut config = resolver.resolve().unwrap();
        assert_eq!(config.theme.0, "dracula");
        assert_eq!(config.editor.tab_size, 2);

        // User disables LSP via UI
        if let Some(lsp_configs) = config.lsp.get_mut("python") {
            for c in lsp_configs.as_mut_slice().iter_mut() {
                c.enabled = false;
            }
        }

        // Save using save_to_layer
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        // Read back the saved config file
        let content = std::fs::read_to_string(&user_config_path).unwrap();
        let json: serde_json::Value = serde_json::from_str(&content).unwrap();

        eprintln!(
            "Saved config:\n{}",
            serde_json::to_string_pretty(&json).unwrap()
        );

        // Verify the delta contains what we changed
        assert_eq!(
            json.get("theme").and_then(|v| v.as_str()),
            Some("dracula"),
            "Theme should be saved (differs from default)"
        );
        assert_eq!(
            json.get("editor")
                .and_then(|e| e.get("tab_size"))
                .and_then(|v| v.as_u64()),
            Some(2),
            "tab_size should be saved (differs from default)"
        );
        assert_eq!(
            json.get("lsp")
                .and_then(|l| l.get("python"))
                .and_then(|p| p.get("enabled"))
                .and_then(|v| v.as_bool()),
            Some(false),
            "lsp.python.enabled should be saved (differs from default)"
        );

        // Reload and verify the full config is correct
        let reloaded = resolver.resolve().unwrap();
        assert_eq!(reloaded.theme.0, "dracula");
        assert_eq!(reloaded.editor.tab_size, 2);
        assert!(!reloaded.lsp["python"].as_slice()[0].enabled);
        // Command should come from defaults
        assert_eq!(reloaded.lsp["python"].as_slice()[0].command, "pylsp");
    }

    /// Test that toggling LSP enabled/disabled preserves the command field.
    ///
    /// 1. Start with empty config (defaults apply, python has command "pylsp")
    /// 2. Disable python LSP, save
    /// 3. Load, enable python LSP, save
    /// 4. Load and verify command is still the default
    #[test]
    fn toggle_lsp_preserves_command() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Step 1: Empty config - defaults apply (python has command "pylsp")
        std::fs::write(&user_config_path, r#"{}"#).unwrap();

        // Load and verify default command
        let config = resolver.resolve().unwrap();
        let original_command = config.lsp["python"].as_slice()[0].command.clone();
        assert!(
            !original_command.is_empty(),
            "Default python LSP should have a command"
        );

        // Step 2: Disable python LSP, save
        let mut config = resolver.resolve().unwrap();
        config.lsp.get_mut("python").unwrap().as_mut_slice()[0].enabled = false;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        // Verify saved file only has enabled:false, not empty command/args
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        assert!(
            !saved_content.contains(r#""command""#),
            "Saved config should not contain 'command' field. File content: {}",
            saved_content
        );
        assert!(
            !saved_content.contains(r#""args""#),
            "Saved config should not contain 'args' field. File content: {}",
            saved_content
        );

        // Step 3: Load again, enable python LSP, save
        let mut config = resolver.resolve().unwrap();
        assert!(!config.lsp["python"].as_slice()[0].enabled);
        config.lsp.get_mut("python").unwrap().as_mut_slice()[0].enabled = true;
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        // Step 4: Load and verify command is still the same
        let config = resolver.resolve().unwrap();
        assert_eq!(
            config.lsp["python"].as_slice()[0].command,
            original_command,
            "Command should be preserved after toggling enabled. Got: '{}'",
            config.lsp["python"].as_slice()[0].command
        );
    }

    /// Issue #631 REPRODUCTION: Config with disabled LSP (no command) should be valid.
    ///
    /// Users write configs like:
    /// ```json
    /// { "lsp": { "python": { "enabled": false } } }
    /// ```
    /// This SHOULD be valid - a disabled LSP doesn't need a command.
    /// But currently it FAILS because `command` is required.
    ///
    /// THIS TEST WILL FAIL until the bug is fixed.
    #[test]
    fn issue_631_disabled_lsp_without_command_should_be_valid() {
        let (_temp, resolver) = create_test_resolver();

        // Create the exact config from issue #631 - disabled LSP without command field
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();
        std::fs::write(
            &user_config_path,
            r#"{
                "lsp": {
                    "json": { "enabled": false },
                    "python": { "enabled": false },
                    "toml": { "enabled": false }
                },
                "theme": "dracula"
            }"#,
        )
        .unwrap();

        // Try to load this config - it SHOULD succeed
        let result = resolver.resolve();

        // THIS ASSERTION FAILS - demonstrating bug #631
        // A disabled LSP config should NOT require a command field
        assert!(
            result.is_ok(),
            "BUG #631: Config with disabled LSP should be valid even without 'command' field. \
             Got parse error: {:?}",
            result.err()
        );

        // Verify the theme was loaded (config parsed correctly)
        let config = result.unwrap();
        assert_eq!(
            config.theme.0, "dracula",
            "Theme should be 'dracula' from config file"
        );
    }

    /// Test that loading a config without command field uses the default command.
    #[test]
    fn loading_lsp_without_command_uses_default() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Write config with rust LSP but no command field
        std::fs::write(
            &user_config_path,
            r#"{ "lsp": { "rust": { "enabled": false } } }"#,
        )
        .unwrap();

        // Load and check that command comes from defaults
        let config = resolver.resolve().unwrap();
        assert_eq!(
            config.lsp["rust"].as_slice()[0].command,
            "rust-analyzer",
            "Command should come from defaults when not in file. Got: '{}'",
            config.lsp["rust"].as_slice()[0].command
        );
        assert!(
            !config.lsp["rust"].as_slice()[0].enabled,
            "enabled should be false from file"
        );
    }

    /// Test simulating the Settings UI flow using save_changes_to_layer:
    /// 1. Load config with defaults
    /// 2. Apply change (toggle enabled) via JSON pointer (like Settings UI does)
    /// 3. Save via save_changes_to_layer with explicit changes
    /// 4. Reload and verify command is preserved
    #[test]
    fn settings_ui_toggle_lsp_preserves_command() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Step 1: Start with empty config
        std::fs::write(&user_config_path, r#"{}"#).unwrap();

        // Load resolved config - should have rust with command="rust-analyzer"
        let config = resolver.resolve().unwrap();
        assert_eq!(
            config.lsp["rust"].as_slice()[0].command,
            "rust-analyzer",
            "Default rust command should be rust-analyzer"
        );
        assert!(
            config.lsp["rust"].as_slice()[0].enabled,
            "Default rust enabled should be true"
        );

        // Step 2: Simulate Settings UI applying a change to disable rust LSP
        // Using save_changes_to_layer with explicit change tracking
        let mut changes = std::collections::HashMap::new();
        changes.insert("/lsp/rust/enabled".to_string(), serde_json::json!(false));
        let deletions = std::collections::HashSet::new();

        // Step 3: Save via save_changes_to_layer
        resolver
            .save_changes_to_layer(&changes, &deletions, ConfigLayer::User)
            .unwrap();

        // Check what was saved to file
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        eprintln!("After disable, file contains:\n{}", saved_content);

        // Step 4: Reload and verify command is preserved
        let reloaded = resolver.resolve().unwrap();
        assert_eq!(
            reloaded.lsp["rust"].as_slice()[0].command,
            "rust-analyzer",
            "Command should be preserved after save/reload (disabled). Got: '{}'",
            reloaded.lsp["rust"].as_slice()[0].command
        );
        assert!(
            !reloaded.lsp["rust"].as_slice()[0].enabled,
            "rust should be disabled"
        );

        // Step 5: Re-enable rust LSP (simulating Settings UI)
        let mut changes = std::collections::HashMap::new();
        changes.insert("/lsp/rust/enabled".to_string(), serde_json::json!(true));
        let deletions = std::collections::HashSet::new();

        // Step 6: Save via save_changes_to_layer
        resolver
            .save_changes_to_layer(&changes, &deletions, ConfigLayer::User)
            .unwrap();

        // Check what was saved to file
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        eprintln!("After re-enable, file contains:\n{}", saved_content);

        // Step 7: Reload and verify command is STILL preserved
        let final_config = resolver.resolve().unwrap();
        assert_eq!(
            final_config.lsp["rust"].as_slice()[0].command,
            "rust-analyzer",
            "Command should be preserved after toggle cycle. Got: '{}'",
            final_config.lsp["rust"].as_slice()[0].command
        );
        assert!(
            final_config.lsp["rust"].as_slice()[0].enabled,
            "rust should be enabled"
        );
    }

    /// Issue #806 REPRODUCTION: Manual config.json edits are lost when saving from Settings UI.
    ///
    /// Scenario:
    /// 1. User manually edits config.json to add custom LSP settings (e.g., rust-analyzer with custom args)
    /// 2. User opens Settings UI and changes a simple setting (e.g., tab_size)
    /// 3. User saves the settings
    /// 4. Result: The manually-added LSP settings are GONE
    ///
    /// Expected behavior: Only the changed setting (tab_size) should be modified;
    /// the manually-added LSP settings should be preserved.
    #[test]
    fn issue_806_manual_config_edits_lost_when_saving_from_ui() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Step 1: User manually creates config.json with custom LSP settings
        // This is the EXACT example from issue #806
        std::fs::write(
            &user_config_path,
            r#"{
                "lsp": {
                    "rust-analyzer": {
                        "enabled": true,
                        "command": "rust-analyzer",
                        "args": ["--log-file", "/tmp/rust-analyzer-{pid}.log"],
                        "languages": ["rust"]
                    }
                }
            }"#,
        )
        .unwrap();

        // Step 2: Load the config (simulating Fresh startup)
        let config = resolver.resolve().unwrap();

        // Verify the custom LSP settings were loaded
        assert!(
            config.lsp.contains_key("rust-analyzer"),
            "Config should contain manually-added 'rust-analyzer' LSP entry"
        );
        let rust_analyzer = &config.lsp["rust-analyzer"].as_slice()[0];
        assert!(rust_analyzer.enabled, "rust-analyzer should be enabled");
        assert_eq!(
            rust_analyzer.command, "rust-analyzer",
            "rust-analyzer command should be preserved"
        );
        assert_eq!(
            rust_analyzer.args,
            Some(vec![
                "--log-file".to_string(),
                "/tmp/rust-analyzer-{pid}.log".to_string()
            ]),
            "rust-analyzer args should be preserved"
        );

        // Step 3: User opens Settings UI and changes tab_size
        // This simulates what SettingsState::apply_changes does
        let mut config_json = serde_json::to_value(&config).unwrap();
        *config_json
            .pointer_mut("/editor/tab_size")
            .expect("path should exist") = serde_json::json!(2);
        let modified_config: crate::config::Config =
            serde_json::from_value(config_json).expect("should deserialize");

        // Step 4: Save via save_to_layer (what save_settings() does)
        resolver
            .save_to_layer(&modified_config, ConfigLayer::User)
            .unwrap();

        // Step 5: Check what was saved to file
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        let saved_json: serde_json::Value = serde_json::from_str(&saved_content).unwrap();

        eprintln!(
            "Issue #806 - Saved config after changing tab_size:\n{}",
            serde_json::to_string_pretty(&saved_json).unwrap()
        );

        // CRITICAL ASSERTION: The "lsp" section with "rust-analyzer" MUST still be present
        assert!(
            saved_json.get("lsp").is_some(),
            "BUG #806: 'lsp' section should NOT be deleted when saving unrelated changes. \
             File content: {}",
            saved_content
        );

        assert!(
            saved_json
                .get("lsp")
                .and_then(|l| l.get("rust-analyzer"))
                .is_some(),
            "BUG #806: 'lsp.rust-analyzer' should NOT be deleted when saving unrelated changes. \
             File content: {}",
            saved_content
        );

        // Verify the custom args are preserved
        let saved_args = saved_json
            .get("lsp")
            .and_then(|l| l.get("rust-analyzer"))
            .and_then(|r| r.get("args"));
        assert!(
            saved_args.is_some(),
            "BUG #806: 'lsp.rust-analyzer.args' should be preserved. File content: {}",
            saved_content
        );
        assert_eq!(
            saved_args.unwrap(),
            &serde_json::json!(["--log-file", "/tmp/rust-analyzer-{pid}.log"]),
            "BUG #806: Custom args should be preserved exactly"
        );

        // Verify the tab_size change was saved
        assert_eq!(
            saved_json
                .get("editor")
                .and_then(|e| e.get("tab_size"))
                .and_then(|v| v.as_u64()),
            Some(2),
            "tab_size should be saved"
        );

        // Step 6: Reload and verify everything is intact
        let reloaded = resolver.resolve().unwrap();
        assert_eq!(
            reloaded.editor.tab_size, 2,
            "tab_size change should be persisted"
        );
        assert!(
            reloaded.lsp.contains_key("rust-analyzer"),
            "BUG #806: rust-analyzer should still exist after reload"
        );
        let reloaded_ra = &reloaded.lsp["rust-analyzer"].as_slice()[0];
        assert_eq!(
            reloaded_ra.args,
            Some(vec![
                "--log-file".to_string(),
                "/tmp/rust-analyzer-{pid}.log".to_string()
            ]),
            "BUG #806: Custom args should survive save/reload cycle"
        );
    }

    /// Issue #806 - Variant: Test with multiple custom settings that don't exist in defaults.
    ///
    /// This tests a broader scenario where the user has added multiple custom
    /// configurations that are not part of the default config structure.
    #[test]
    fn issue_806_custom_lsp_entries_preserved_across_unrelated_changes() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // User creates config with a completely custom LSP server not in defaults
        std::fs::write(
            &user_config_path,
            r#"{
                "theme": "dracula",
                "lsp": {
                    "my-custom-lsp": {
                        "enabled": true,
                        "command": "/usr/local/bin/my-custom-lsp",
                        "args": ["--verbose", "--config", "/etc/my-lsp.json"],
                        "languages": ["mycustomlang"]
                    }
                },
                "languages": {
                    "mycustomlang": {
                        "extensions": [".mcl"],
                        "grammar": "mycustomlang"
                    }
                }
            }"#,
        )
        .unwrap();

        // Load and verify custom settings exist
        let config = resolver.resolve().unwrap();
        assert!(
            config.lsp.contains_key("my-custom-lsp"),
            "Custom LSP entry should be loaded"
        );
        assert!(
            config.languages.contains_key("mycustomlang"),
            "Custom language should be loaded"
        );

        // User changes only line_numbers in Settings UI
        let mut config_json = serde_json::to_value(&config).unwrap();
        *config_json
            .pointer_mut("/editor/line_numbers")
            .expect("path should exist") = serde_json::json!(false);
        let modified_config: crate::config::Config =
            serde_json::from_value(config_json).expect("should deserialize");

        // Save
        resolver
            .save_to_layer(&modified_config, ConfigLayer::User)
            .unwrap();

        // Verify file still contains custom LSP
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        let saved_json: serde_json::Value = serde_json::from_str(&saved_content).unwrap();

        eprintln!(
            "Saved config:\n{}",
            serde_json::to_string_pretty(&saved_json).unwrap()
        );

        // Custom LSP must be preserved
        assert!(
            saved_json
                .get("lsp")
                .and_then(|l| l.get("my-custom-lsp"))
                .is_some(),
            "BUG #806: Custom LSP 'my-custom-lsp' should be preserved. Got: {}",
            saved_content
        );

        // Custom language must be preserved
        assert!(
            saved_json
                .get("languages")
                .and_then(|l| l.get("mycustomlang"))
                .is_some(),
            "BUG #806: Custom language 'mycustomlang' should be preserved. Got: {}",
            saved_content
        );

        // Reload and verify
        let reloaded = resolver.resolve().unwrap();
        assert!(
            reloaded.lsp.contains_key("my-custom-lsp"),
            "Custom LSP should survive save/reload"
        );
        assert!(
            reloaded.languages.contains_key("mycustomlang"),
            "Custom language should survive save/reload"
        );
        assert!(
            !reloaded.editor.line_numbers,
            "line_numbers change should be applied"
        );
    }

    /// Issue #806 - Scenario 2: External file modification after Fresh is running.
    ///
    /// This is the most likely real-world scenario:
    /// 1. User starts Fresh with default/existing config (loaded into memory)
    /// 2. User manually edits config.json WHILE Fresh is running (external edit)
    /// 3. User opens Settings UI in Fresh and changes a simple setting
    /// 4. User saves from Settings UI
    /// 5. BUG: The external edits are LOST because Fresh's in-memory config
    ///    doesn't have them
    ///
    /// This test verifies that even if the file was modified externally,
    /// the save operation should preserve those external changes.
    #[test]
    fn issue_806_external_file_modification_lost_on_ui_save() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Step 1: User starts Fresh with a simple config
        std::fs::write(&user_config_path, r#"{"theme": "monokai"}"#).unwrap();

        // Step 2: Fresh loads the config (simulating startup)
        let config_at_startup = resolver.resolve().unwrap();
        assert_eq!(config_at_startup.theme.0, "monokai");
        assert!(
            !config_at_startup.lsp.contains_key("rust-analyzer"),
            "No custom LSP at startup"
        );

        // Step 3: User externally edits config.json (e.g., with another editor)
        // to add custom LSP settings. Fresh doesn't see this change yet.
        std::fs::write(
            &user_config_path,
            r#"{
                "theme": "monokai",
                "lsp": {
                    "rust-analyzer": {
                        "enabled": true,
                        "command": "rust-analyzer",
                        "args": ["--log-file", "/tmp/ra.log"]
                    }
                }
            }"#,
        )
        .unwrap();

        // Step 4: User opens Settings UI and changes tab_size
        // The Settings UI works with the IN-MEMORY config (config_at_startup)
        // which does NOT have the external LSP changes
        let mut config_json = serde_json::to_value(&config_at_startup).unwrap();
        *config_json
            .pointer_mut("/editor/tab_size")
            .expect("path should exist") = serde_json::json!(2);
        let modified_config: crate::config::Config =
            serde_json::from_value(config_json).expect("should deserialize");

        // Step 5: User saves from Settings UI
        // This is where the bug occurs - the in-memory config (without LSP)
        // is saved, overwriting the external changes
        resolver
            .save_to_layer(&modified_config, ConfigLayer::User)
            .unwrap();

        // Step 6: Check what was saved
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        let saved_json: serde_json::Value = serde_json::from_str(&saved_content).unwrap();

        eprintln!(
            "Issue #806 scenario 2 - After UI save (external edits should be preserved):\n{}",
            serde_json::to_string_pretty(&saved_json).unwrap()
        );

        // This assertion will FAIL if the bug exists
        // The LSP section added externally should be preserved
        // BUT with current implementation, it will be LOST because
        // save_to_layer computes delta from in-memory config (which has no LSP)
        // vs system defaults, NOT from the current file contents
        assert!(
            saved_json.get("lsp").is_some(),
            "BUG #806: External edits to config.json were lost! \
             The 'lsp' section added while Fresh was running should be preserved. \
             Saved content: {}",
            saved_content
        );

        assert!(
            saved_json
                .get("lsp")
                .and_then(|l| l.get("rust-analyzer"))
                .is_some(),
            "BUG #806: rust-analyzer config should be preserved"
        );
    }

    /// Issue #806 - Scenario 3: Multiple users/processes editing config
    ///
    /// Even more edge case: Config is modified by another process right before save.
    /// This demonstrates that save_to_layer() should ideally do a read-modify-write
    /// operation, not just a write.
    #[test]
    fn issue_806_concurrent_modification_scenario() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Start with empty config
        std::fs::write(&user_config_path, r#"{}"#).unwrap();

        // Load config
        let mut config = resolver.resolve().unwrap();

        // Modify in memory: change tab_size
        config.editor.tab_size = 8;

        // Meanwhile, another process adds LSP config to the file
        std::fs::write(
            &user_config_path,
            r#"{
                "lsp": {
                    "custom-lsp": {
                        "enabled": true,
                        "command": "/usr/bin/custom-lsp"
                    }
                }
            }"#,
        )
        .unwrap();

        // Now save our in-memory config
        // With current implementation, this will OVERWRITE the concurrent changes
        resolver.save_to_layer(&config, ConfigLayer::User).unwrap();

        // Check result
        let saved_content = std::fs::read_to_string(&user_config_path).unwrap();
        let saved_json: serde_json::Value = serde_json::from_str(&saved_content).unwrap();

        eprintln!(
            "Concurrent modification scenario result:\n{}",
            serde_json::to_string_pretty(&saved_json).unwrap()
        );

        // Verify our change was saved
        assert_eq!(
            saved_json
                .get("editor")
                .and_then(|e| e.get("tab_size"))
                .and_then(|v| v.as_u64()),
            Some(8),
            "Our tab_size change should be saved"
        );

        // The concurrent LSP change will be lost with current implementation
        // This is a known limitation - documenting it here
        // A proper fix would involve read-modify-write with conflict detection
        //
        // For now, we just document that this scenario loses concurrent changes:
        let lsp_preserved = saved_json.get("lsp").is_some();
        if !lsp_preserved {
            eprintln!(
                "NOTE: Concurrent file modifications are lost with current implementation. \
                 This is expected behavior but could be improved with read-modify-write pattern."
            );
        }
    }

    /// Test that universal_lsp config round-trips through save/load correctly.
    /// This exercises the PartialConfig From/resolve_with_defaults paths.
    #[test]
    fn universal_lsp_round_trip_via_config_resolver() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        // Write a config that enables quicklsp
        std::fs::write(
            &user_config_path,
            r#"{
                "universal_lsp": {
                    "quicklsp": { "enabled": true, "auto_start": true }
                }
            }"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();

        // quicklsp should be enabled (user override merged with defaults)
        assert!(config.universal_lsp.contains_key("quicklsp"));
        let server = &config.universal_lsp["quicklsp"].as_slice()[0];
        assert!(server.enabled, "User override should enable quicklsp");
        assert!(server.auto_start, "User override should enable auto_start");
        assert_eq!(
            server.command, "quicklsp",
            "Command should come from defaults"
        );
    }

    /// Test that universal_lsp supports adding custom servers alongside defaults.
    #[test]
    fn universal_lsp_custom_server_merges_with_defaults() {
        let (_temp, resolver) = create_test_resolver();
        let user_config_path = resolver.user_config_path();
        std::fs::create_dir_all(user_config_path.parent().unwrap()).unwrap();

        std::fs::write(
            &user_config_path,
            r#"{
                "universal_lsp": {
                    "my-universal-server": {
                        "command": "my-server-bin",
                        "enabled": true
                    }
                }
            }"#,
        )
        .unwrap();

        let config = resolver.resolve().unwrap();

        // Custom server should be present
        assert!(
            config.universal_lsp.contains_key("my-universal-server"),
            "Custom universal server should be loaded"
        );
        assert_eq!(
            config.universal_lsp["my-universal-server"].as_slice()[0].command,
            "my-server-bin"
        );

        // Default quicklsp should still be present (merged from defaults)
        assert!(
            config.universal_lsp.contains_key("quicklsp"),
            "Default quicklsp should be preserved when adding custom servers"
        );
    }

    /// Test that the PartialConfig conversion (Config -> PartialConfig -> Config)
    /// preserves universal_lsp entries. This catches bugs where universal_lsp
    /// is missing from the PartialConfig struct or its From/resolve impls.
    #[test]
    fn universal_lsp_partial_config_round_trip() {
        use crate::partial_config::PartialConfig;

        let mut config = Config::default();
        // Enable quicklsp in the original config
        if let Some(quicklsp) = config.universal_lsp.get_mut("quicklsp") {
            quicklsp.as_mut_slice()[0].enabled = true;
        }

        // Convert to partial and back
        let partial = PartialConfig::from(&config);
        let resolved = partial.resolve();

        // Verify universal_lsp survived the round trip
        assert!(
            resolved.universal_lsp.contains_key("quicklsp"),
            "quicklsp should survive Config -> PartialConfig -> Config round trip"
        );
        assert!(
            resolved.universal_lsp["quicklsp"].as_slice()[0].enabled,
            "quicklsp enabled state should be preserved through round trip"
        );
    }
}
