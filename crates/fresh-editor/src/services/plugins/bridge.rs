use crate::config_io::DirectoryContext;
use crate::i18n;
use crate::input::command_registry::CommandRegistry;
use crate::model::filesystem::FileSystem;
use crate::services::plugins::owned_store::OwnedStore;
use crate::services::signal_handler;
use crate::view::theme;
use fresh_core::api::DirEntry as PluginDirEntry;
use fresh_core::services::{PluginFileStat, PluginFilesystem, PluginServiceBridge};
use fresh_editor_core::model::host_path::AsHostPath;
use std::any::Any;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use fresh_core::WindowId;

/// Per-window filesystem registry: maps each live window to its authority
/// backend, plus which window is active. The editor rebuilds it from its
/// windows whenever it refreshes the plugin state snapshot, so plugin file I/O
/// can target a specific window (or the active one) regardless of focus — the
/// filesystem counterpart of addressing a window by `bufferId`.
pub struct WindowFsRegistry {
    inner: RwLock<WindowFsRegistryInner>,
}

struct WindowFsRegistryInner {
    /// The active window; none until the editor's first snapshot refresh.
    active: Option<WindowId>,
    /// The boot window's backend, the active one's until then.
    seed: Arc<dyn FileSystem + Send + Sync>,
    map: HashMap<WindowId, Arc<dyn FileSystem + Send + Sync>>,
}

impl WindowFsRegistry {
    /// Seed with the boot window's backend, the active one's. The editor
    /// replaces this with the real window set on the first snapshot
    /// refresh, which runs during startup before any plugin executes.
    pub fn new(seed: Arc<dyn FileSystem + Send + Sync>) -> Self {
        Self {
            inner: RwLock::new(WindowFsRegistryInner {
                active: None,
                seed,
                map: HashMap::new(),
            }),
        }
    }

    /// Replace the whole registry from the editor's current windows.
    pub fn rebuild(
        &self,
        active: WindowId,
        entries: Vec<(WindowId, Arc<dyn FileSystem + Send + Sync>)>,
    ) {
        let mut inner = self.inner.write().unwrap();
        inner.active = Some(active);
        inner.map = entries.into_iter().collect();
    }

    /// The backend for `window`, or the active window's when `None`. Returns
    /// `None` if the requested window no longer exists.
    fn get(&self, window: Option<&WindowId>) -> Option<Arc<dyn FileSystem + Send + Sync>> {
        let inner = self.inner.read().unwrap();
        match window.or(inner.active.as_ref()) {
            Some(id) => inner.map.get(id).cloned(),
            None => Some(Arc::clone(&inner.seed)),
        }
    }
}

/// Resolves the concrete backend a [`RoutedFilesystem`] should use for the
/// current call. Returns `None` when the target is unavailable (e.g. a window
/// that has closed), in which case every operation fails rather than silently
/// retargeting.
type FsResolver = Arc<dyn Fn() -> Option<Arc<dyn FileSystem + Send + Sync>> + Send + Sync>;

/// [`PluginFilesystem`] that routes every operation to a backend chosen per
/// call by its resolver — either a fixed local-host filesystem (`LocalPath`)
/// or a window's authority looked up live in a [`WindowFsRegistry`].
pub struct RoutedFilesystem {
    resolve: FsResolver,
}

impl RoutedFilesystem {
    /// Always route to `fs` (used for the local editor host).
    pub fn fixed(fs: Arc<dyn FileSystem + Send + Sync>) -> Self {
        Self {
            resolve: Arc::new(move || Some(Arc::clone(&fs))),
        }
    }

    /// Route to `window`'s authority (or the active window's) looked up in
    /// `registry` on each call.
    pub fn window(registry: Arc<WindowFsRegistry>, window: Option<WindowId>) -> Self {
        Self {
            resolve: Arc::new(move || registry.get(window.as_ref())),
        }
    }

    /// Ensure `path`'s parent directory exists, creating it if necessary.
    /// Returns false only when creation was required and failed.
    fn ensure_parent(fs: &dyn FileSystem, path: &Path) -> bool {
        if let Some(parent) = path.parent() {
            if !parent.as_os_str().is_empty()
                && !fs.exists(parent.as_host())
                && fs.create_dir_all(parent.as_host()).is_err()
            {
                return false;
            }
        }
        true
    }
}

impl PluginFilesystem for RoutedFilesystem {
    fn read_file(&self, path: &Path) -> Option<Vec<u8>> {
        (self.resolve)()?.read_file(path.as_host()).ok()
    }

    fn write_file(&self, path: &Path, contents: &[u8]) -> bool {
        let Some(fs) = (self.resolve)() else {
            return false;
        };
        // Create-only, as this has always claimed to be. The underlying
        // `write_file` replaces its target, so without this check a plugin
        // aiming at an existing path destroyed it.
        if fs.exists(path.as_host()) {
            return false;
        }
        Self::ensure_parent(fs.as_ref(), path) && fs.write_file(path.as_host(), contents).is_ok()
    }

    fn replace_file(&self, path: &Path, contents: &[u8]) -> bool {
        let Some(fs) = (self.resolve)() else {
            return false;
        };
        Self::ensure_parent(fs.as_ref(), path) && fs.write_file(path.as_host(), contents).is_ok()
    }

    fn exists(&self, path: &Path) -> bool {
        (self.resolve)()
            .map(|fs| fs.exists(path.as_host()))
            .unwrap_or(false)
    }

    fn read_dir(&self, path: &Path) -> Vec<PluginDirEntry> {
        let Some(fs) = (self.resolve)() else {
            return Vec::new();
        };
        match fs.read_dir(path.as_host()) {
            Ok(entries) => entries
                .into_iter()
                .map(|e| PluginDirEntry {
                    name: e.name.clone(),
                    is_file: e.is_file(),
                    is_dir: e.is_dir(),
                })
                .collect(),
            Err(_) => Vec::new(),
        }
    }

    fn create_dir_all(&self, path: &Path) -> bool {
        let Some(fs) = (self.resolve)() else {
            return false;
        };
        fs.is_dir(path.as_host()).unwrap_or(false) || fs.create_dir_all(path.as_host()).is_ok()
    }

    fn stat(&self, path: &Path) -> Option<PluginFileStat> {
        let fs = (self.resolve)()?;
        let md = fs.metadata(path.as_host()).ok()?;
        Some(PluginFileStat {
            is_file: fs.is_file(path.as_host()).unwrap_or(false),
            is_dir: fs.is_dir(path.as_host()).unwrap_or(false),
            size: md.size,
            readonly: md.is_readonly,
        })
    }

    fn canonicalize(&self, path: &Path) -> Option<PathBuf> {
        (self.resolve)()?
            .canonicalize(path.as_host())
            .ok()
            .map(Into::into)
    }
}

pub struct EditorServiceBridge {
    pub command_registry: Arc<RwLock<CommandRegistry>>,
    pub dir_context: DirectoryContext,
    pub theme_cache: Arc<RwLock<std::collections::HashMap<String, serde_json::Value>>>,
    /// Local-host plugin filesystem — always the editor host, regardless of
    /// authority. Backs `LocalPath` values.
    pub local_plugin_fs: Arc<dyn PluginFilesystem>,
    /// Per-window authority backends; the editor rebuilds it on each snapshot
    /// refresh. Backs bare-string paths (active window) and `WindowPath` values
    /// (a specific window).
    pub window_registry: Arc<WindowFsRegistry>,
    /// Editor-owned removal and replacement, keyed by name rather than path.
    /// Plugins have no path-taking delete; everything that removes something
    /// resolves the path here instead. See `owned_store`.
    pub owned_store: Arc<OwnedStore>,
}

impl PluginServiceBridge for EditorServiceBridge {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn wake_editor(&self) {
        crate::services::async_bridge::wake_main_loop();
    }

    fn authority_filesystem(&self, window: Option<&WindowId>) -> Arc<dyn PluginFilesystem> {
        Arc::new(RoutedFilesystem::window(
            Arc::clone(&self.window_registry),
            window.cloned(),
        ))
    }

    fn local_filesystem(&self) -> Arc<dyn PluginFilesystem> {
        Arc::clone(&self.local_plugin_fs)
    }

    fn translate(&self, plugin_name: &str, key: &str, args: &HashMap<String, String>) -> String {
        i18n::translate_plugin_string(plugin_name, key, args)
    }

    fn current_locale(&self) -> String {
        i18n::current_locale()
    }

    fn set_js_execution_state(&self, state: String) {
        signal_handler::set_js_execution_state(state);
    }

    fn clear_js_execution_state(&self) {
        signal_handler::clear_js_execution_state();
    }

    fn get_theme_schema(&self) -> serde_json::Value {
        theme::get_theme_schema()
    }

    fn get_builtin_themes(&self) -> serde_json::Value {
        theme::get_builtin_themes()
    }

    fn get_all_themes(&self) -> serde_json::Value {
        let cache = self.theme_cache.read().unwrap();
        let map: serde_json::Map<String, serde_json::Value> =
            cache.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
        serde_json::Value::Object(map)
    }

    fn register_plugin_strings(
        &self,
        plugin_name: &str,
        strings: HashMap<String, HashMap<String, String>>,
    ) {
        i18n::register_plugin_strings(plugin_name, strings);
    }

    fn register_plugin_strings_from(
        &self,
        plugin_name: &str,
        strings: HashMap<String, HashMap<String, String>>,
        source: &std::path::Path,
    ) {
        fresh_i18n::register_plugin_strings_from(plugin_name, strings, source);
    }

    fn unregister_plugin_strings(&self, plugin_name: &str) {
        i18n::unregister_plugin_strings(plugin_name);
    }

    fn register_command(&self, command: fresh_core::command::Command) {
        // Convert fresh_core::command::Command to crate::input::commands::Command
        use crate::input::commands::{Command as EditorCommand, CommandSource};
        use crate::input::keybindings::{Action, KeyContext};

        let editor_command = EditorCommand {
            name: command.name,
            description: command.description,
            action: Action::PluginAction(command.action_name),
            contexts: vec![KeyContext::Global],
            custom_contexts: command.custom_contexts,
            source: CommandSource::Plugin(command.plugin_name),
            terminal_bypass: command.terminal_bypass,
        };
        self.command_registry
            .read()
            .unwrap()
            .register(editor_command);
    }

    fn unregister_command(&self, name: &str) {
        self.command_registry.read().unwrap().unregister(name);
    }

    fn unregister_commands_by_prefix(&self, prefix: &str) {
        self.command_registry
            .read()
            .unwrap()
            .unregister_by_prefix(prefix);
    }

    fn unregister_commands_by_plugin(&self, plugin_name: &str) {
        self.command_registry
            .read()
            .unwrap()
            .unregister_by_plugin(plugin_name);
    }

    fn plugins_dir(&self) -> PathBuf {
        self.dir_context.plugins_dir()
    }

    fn config_dir(&self) -> PathBuf {
        self.dir_context.config_dir.clone()
    }

    fn data_dir(&self) -> PathBuf {
        self.dir_context.data_dir.clone()
    }

    // Editor-owned mutation. Each of these takes a name, never a path: the
    // store resolves it, so a plugin cannot aim a removal at a path of its
    // own choosing. See `owned_store` for why that distinction is the whole
    // point.

    fn scratch_create(&self, label: &str) -> Option<String> {
        self.owned_store.scratch_create(label)
    }

    fn scratch_path(&self, token: &str) -> Option<PathBuf> {
        self.owned_store.scratch_path(token)
    }

    fn scratch_discard(&self, token: &str) -> bool {
        self.owned_store.scratch_discard(token)
    }

    fn install_scratch(&self, token: &str, kind: &str, name: &str, subpath: &str) -> bool {
        self.owned_store.install_scratch(token, kind, name, subpath)
    }

    fn scratch_from_directory(&self, from: &Path) -> Option<String> {
        self.owned_store.scratch_from_directory(from)
    }

    fn uninstall_package(&self, kind: &str, name: &str) -> bool {
        self.owned_store.uninstall_package(kind, name)
    }

    fn trash_theme(&self, name: &str) -> bool {
        self.owned_store.trash_theme(name)
    }

    fn state_set(&self, namespace: &str, key: &str, value: &str) -> bool {
        self.owned_store.state_set(namespace, key, value)
    }

    fn state_get(&self, namespace: &str, key: &str) -> Option<String> {
        self.owned_store.state_get(namespace, key)
    }

    fn state_keys(&self, namespace: &str) -> Vec<String> {
        self.owned_store.state_keys(namespace)
    }

    fn state_delete(&self, namespace: &str, key: &str) -> bool {
        self.owned_store.state_delete(namespace, key)
    }

    fn home_dir(&self) -> Option<PathBuf> {
        self.dir_context.home_dir.clone()
    }

    fn terminal_dir(&self, working_dir: &std::path::Path) -> PathBuf {
        self.dir_context.terminal_dir_for(working_dir)
    }

    fn working_data_dir(&self, working_dir: &std::path::Path) -> PathBuf {
        self.dir_context.working_data_dir_for(working_dir)
    }

    fn builtin_file_icons(&self) -> serde_json::Value {
        crate::view::file_icons::builtin_json()
    }

    fn get_theme_data(&self, key_or_name: &str) -> Option<serde_json::Value> {
        // Any form the `theme` setting takes (a key, `builtin://NAME`, a
        // path, a bare name) resolves as the registry resolves it: the cache
        // is the registry's, each entry naming its key, pack and name.
        let cache = self.theme_cache.read().unwrap();
        // In the registry's order, which decides between themes sharing a name.
        let mut ordered: Vec<(u64, crate::view::theme::ThemeInfo)> = cache
            .iter()
            .map(|(key, v)| {
                let field = |name: &str| v.get(name).and_then(|f| f.as_str()).unwrap_or_default();
                let order = v.get("_order").and_then(|o| o.as_u64()).unwrap_or(u64::MAX);
                let info = crate::view::theme::ThemeInfo {
                    name: field("_name").to_string(),
                    pack: field("_pack").to_string(),
                    key: key.clone(),
                };
                (order, info)
            })
            .collect();
        ordered.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.key.cmp(&b.1.key)));
        let theme_list: Vec<crate::view::theme::ThemeInfo> =
            ordered.into_iter().map(|(_, info)| info).collect();
        let themes_dir = self.dir_context.themes_dir();
        let key = crate::view::theme::resolve_theme_key(
            key_or_name,
            |key| cache.contains_key(key),
            &theme_list,
            Some(&themes_dir),
        )?;
        cache.get(&key).cloned()
    }

    fn save_theme_file(&self, name: &str, content: &str) -> Result<String, String> {
        let themes_dir = self.dir_context.themes_dir();
        if !themes_dir.exists() {
            std::fs::create_dir_all(&themes_dir).map_err(|e| e.to_string())?;
        }
        let path = themes_dir.join(format!("{}.json", name));
        std::fs::write(&path, content).map_err(|e| e.to_string())?;
        Ok(path.to_string_lossy().to_string())
    }

    fn theme_file_exists(&self, name: &str) -> bool {
        let themes_dir = self.dir_context.themes_dir();
        themes_dir.join(format!("{}.json", name)).exists()
    }
}
