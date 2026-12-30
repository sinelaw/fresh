//! Editor construction and initialization.
//!
//! `Editor::new` and friends — the entry points that take a configuration,
//! terminal dimensions, color capability, and filesystem implementation
//! and return a ready-to-use Editor with every field initialized.
//!
//! Also includes `start_background_grammar_build`, which kicks off the
//! initial grammar registry build asynchronously so startup doesn't block.

// Re-use everything mod.rs imports — the constructors touch every field
// on Editor and most of the types in the module.
use super::*;

/// Phase-timing helper used when `FRESH_TEST_TIMING=1` is set so test
/// authors can see where `Editor::with_options` spends its wall clock.
/// No-op when the env var is unset; printed to stderr otherwise.
struct InitTimer {
    label: &'static str,
    start: std::time::Instant,
    last: std::time::Instant,
    enabled: bool,
}

impl InitTimer {
    fn start(label: &'static str) -> Self {
        let enabled = std::env::var("FRESH_TEST_TIMING").is_ok_and(|v| !v.is_empty() && v != "0");
        let now = std::time::Instant::now();
        if enabled {
            eprintln!("[timing] {label}  start");
        }
        Self {
            label,
            start: now,
            last: now,
            enabled,
        }
    }
    fn phase(&mut self, name: &str) {
        if !self.enabled {
            return;
        }
        let now = std::time::Instant::now();
        let delta = now.duration_since(self.last);
        let cumul = now.duration_since(self.start);
        eprintln!(
            "[timing]     {name:<30} +{delta:>8.1}ms  (cumul {cumul:.1}ms)",
            name = name,
            delta = delta.as_secs_f64() * 1000.0,
            cumul = cumul.as_secs_f64() * 1000.0,
        );
        self.last = now;
    }
    fn finish(self) {
        if !self.enabled {
            return;
        }
        eprintln!(
            "[timing] {label}  total {total:.1}ms",
            label = self.label,
            total = self.start.elapsed().as_secs_f64() * 1000.0,
        );
    }
}

/// Set a value at a dot-separated path inside a JSON object, creating
/// intermediate maps as needed.
fn set_dot_path(root: &mut serde_json::Value, path: &str, value: serde_json::Value) {
    set_json_pointer(root, &json_pointer_for_dot_path(path), value);
}

/// Set a value at an RFC 6901 JSON pointer inside a JSON object, creating
/// intermediate maps as needed (and replacing a non-object in the way).
fn set_json_pointer(root: &mut serde_json::Value, pointer: &str, value: serde_json::Value) {
    let segments: Vec<String> = pointer
        .split('/')
        .skip(1)
        .map(|s| s.replace("~1", "/").replace("~0", "~"))
        .collect();
    let Some((last, parents)) = segments.split_last() else {
        return;
    };
    let mut cur = root;
    for seg in parents {
        if !cur.is_object() {
            *cur = serde_json::Value::Object(serde_json::Map::new());
        }
        cur = cur
            .as_object_mut()
            .unwrap()
            .entry(seg.clone())
            .or_insert(serde_json::Value::Null);
    }
    if !cur.is_object() {
        *cur = serde_json::Value::Object(serde_json::Map::new());
    }
    cur.as_object_mut().unwrap().insert(last.clone(), value);
}

/// Config values the session set that no config file holds, by JSON
/// pointer, in the order they were set: `setSetting(path, value)` writes,
/// and the languages plugins register with `registerLanguageConfig` (the
/// whole `/languages/<id>` entry). A config re-resolved from disk (a
/// Settings save, `reloadConfig()`) gets them laid back on top — otherwise
/// the next save would silently undo them (#3791).
#[derive(Debug, Default, Clone)]
pub(crate) struct RuntimeSettings(Vec<(String, serde_json::Value)>);

impl RuntimeSettings {
    /// Remember `value` at `pointer`, replacing an earlier value there.
    pub(crate) fn set(&mut self, pointer: String, value: serde_json::Value) {
        self.forget(&pointer);
        self.0.push((pointer, value));
    }

    pub(crate) fn forget(&mut self, pointer: &str) {
        self.0.retain(|(p, _)| p != pointer);
    }

    /// Lay the values onto `config`, freshly resolved from disk, in the
    /// order they were set. `changed_pointers` are the JSON pointers just
    /// written to disk: a value on (or under, or above) one of them is
    /// superseded by that newer, explicit change — the entry is the user's
    /// from now on — and is forgotten.
    pub(crate) fn reapply(
        &mut self,
        config: &mut crate::config::Config,
        changed_pointers: &[String],
    ) {
        self.supersede(changed_pointers);
        if self.0.is_empty() {
            return;
        }
        let mut json = serde_json::to_value(&*config).unwrap_or_default();
        for (pointer, value) in &self.0 {
            set_json_pointer(&mut json, pointer, value.clone());
        }
        match serde_json::from_value::<crate::config::Config>(json) {
            Ok(merged) => *config = merged,
            Err(e) => tracing::warn!("Could not re-apply setSetting values: {e}"),
        }
    }

    /// `changed_pointers` were just written to disk: a value on (or under,
    /// or above) one of them is superseded by that newer, explicit change
    /// and is forgotten.
    pub(crate) fn supersede(&mut self, changed_pointers: &[String]) {
        self.0.retain(|(pointer, _)| {
            !changed_pointers
                .iter()
                .any(|c| super::pointers_overlap(pointer, c))
        });
    }
}

/// A settings field a plugin declared (`defineConfigX`), as its default
/// is laid over the config: the plugin, the field, the default, and whether
/// the field is a map (`defineConfigMap`, see [`insert_plugin_setting_default`]).
pub(crate) type DeclaredDefault = (String, String, serde_json::Value, bool);

/// Whether a declared field's schema is a map's (`defineConfigMap`): an
/// object of entries by name.
fn is_map_schema(field_schema: &serde_json::Value) -> bool {
    field_schema.get("type").and_then(|t| t.as_str()) == Some("object")
        && field_schema
            .get("additionalProperties")
            .is_some_and(|a| a.is_object())
}

/// The defaults of the fields declared in plugins' accumulated schemas
/// (`plugin name -> {"properties": {field: {"default": …}}}`).
pub(crate) fn declared_defaults(
    schemas: &HashMap<String, serde_json::Value>,
) -> Vec<DeclaredDefault> {
    let mut out = Vec::new();
    for (plugin_name, schema) in schemas {
        let Some(props) = schema.get("properties").and_then(|p| p.as_object()) else {
            continue;
        };
        for (field_name, field_schema) in props {
            if let Some(default) = field_schema.get("default") {
                out.push((
                    plugin_name.clone(),
                    field_name.clone(),
                    default.clone(),
                    is_map_schema(field_schema),
                ));
            }
        }
    }
    out
}

/// Lay a session's config state that no config file holds onto a config
/// freshly resolved from disk: the `setSetting` writes (`runtime`; one on
/// or around a pointer of `changed_pointers`, just written to disk, is
/// forgotten), then the default of each plugin-declared settings field the
/// config leaves unset (`defaults`). What `getConfig()` and
/// `getPluginConfig()` read: the editor's own session, and a workspace
/// server client's (`config.get`).
pub(crate) fn lay_session_settings(
    config: &mut crate::config::Config,
    runtime: &mut RuntimeSettings,
    defaults: &[DeclaredDefault],
    changed_pointers: &[String],
) {
    runtime.reapply(config, changed_pointers);
    for (plugin_name, field_name, default, map) in defaults {
        insert_plugin_setting_default(config, plugin_name, field_name, default.clone(), *map);
    }
}

/// `config` with `value` at dot path `path`, as `setSetting` sets it: the
/// config round-tripped through JSON, refused when that is no config.
pub(crate) fn with_setting(
    config: &crate::config::Config,
    path: &str,
    value: serde_json::Value,
) -> Result<crate::config::Config, serde_json::Error> {
    if grants_trust(path) {
        return Err(serde::de::Error::custom(
            "only the user can set workspace trust",
        ));
    }
    let mut json = serde_json::to_value(config).unwrap_or_default();
    set_dot_path(&mut json, path, value);
    serde_json::from_value::<crate::config::Config>(json)
}

/// Whether dot path `path` is in `workspace_trust`, which plugins may not
/// set: they can ask for trust, never grant it.
pub(crate) fn grants_trust(path: &str) -> bool {
    path.split('.').find(|s| !s.is_empty()) == Some("workspace_trust")
}

/// Set `plugins.<plugin>.settings.<field>` to `default` unless the config
/// already has a value there. For a map (`map`), the default's entries the
/// config's map lacks are added to it by name: a user who changed one entry
/// still sees and has the others (the Settings UI lists them, and saves only
/// the entries that differ), and an entry the user removed comes back.
fn insert_plugin_setting_default(
    config: &mut crate::config::Config,
    plugin_name: &str,
    field_name: &str,
    default: serde_json::Value,
    map: bool,
) {
    let entry = config.plugins.entry(plugin_name.to_string()).or_default();
    if !entry.settings.is_object() {
        entry.settings = serde_json::Value::Object(Default::default());
    }
    if let serde_json::Value::Object(settings) = &mut entry.settings {
        match (settings.get_mut(field_name), default) {
            (Some(serde_json::Value::Object(have)), serde_json::Value::Object(entries)) if map => {
                for (name, value) in entries {
                    have.entry(name).or_insert(value);
                }
            }
            (Some(_), _) => {}
            (None, default) => {
                settings.insert(field_name.to_string(), default);
            }
        }
    }
}

/// Record a plugin a directory load found (`discovered`: its path, and the
/// enabled state and settings the config had when the load began). A
/// plugin already in the config keeps the settings it has now: its
/// `defineConfigX` defaults may have been laid over them while the load ran
/// (a map's built-in entries among them), and the load's copy predates that.
fn merge_discovered_plugin(
    plugins: &mut HashMap<String, fresh_core::config::PluginConfig>,
    name: String,
    discovered: fresh_core::config::PluginConfig,
) {
    match plugins.get_mut(&name) {
        Some(have) => {
            have.path = discovered.path;
            have.enabled = discovered.enabled;
        }
        None => {
            plugins.insert(name, discovered);
        }
    }
}

/// Translate a `setSetting`-style dot path into an RFC 6901 JSON pointer.
///
/// `~` and `/` are escaped because a pointer says so; no config key contains
/// either today, and a silently mangled pointer is worse than a pedantic one.
pub(crate) fn json_pointer_for_dot_path(path: &str) -> String {
    json_pointer(path.split('.').filter(|s| !s.is_empty()))
}

/// The RFC 6901 JSON pointer to the value at `segments`, each escaped (`~`
/// and `/`): a key holding a `.` — a language id, say — which a dot path
/// can't name.
pub(crate) fn json_pointer<'a>(segments: impl IntoIterator<Item = &'a str>) -> String {
    let mut pointer = String::new();
    for segment in segments {
        pointer.push('/');
        pointer.push_str(&segment.replace('~', "~0").replace('/', "~1"));
    }
    pointer
}

/// Whether `pointer` names a setting the config write path will actually
/// keep, holding a value of the shape that setting expects.
///
/// The runtime twin of the `config_keys` validator: build a document holding
/// only this pointer, push it through `PartialConfig` — the shape
/// `save_changes_to_layer` validates writes against — and check the value
/// survives unchanged. An unknown key is dropped by serde on the way through
/// and fails here; so does a real key given the wrong type.
pub(crate) fn pointer_is_a_real_setting(
    path: &str,
    pointer: &str,
    value: &serde_json::Value,
) -> bool {
    if pointer.is_empty() {
        return false;
    }
    let mut doc = serde_json::Value::Object(Default::default());
    set_dot_path(&mut doc, path, value.clone());
    let Ok(partial) = serde_json::from_value::<crate::partial_config::PartialConfig>(doc) else {
        return false;
    };
    let Ok(round) = serde_json::to_value(&partial) else {
        return false;
    };
    round
        .pointer(pointer)
        .is_some_and(|kept| survives(value, kept))
}

/// Whether everything `written` says is in `kept`, what reading it back
/// made of it: each key with what it holds, each list item for item. `kept`
/// may say more — the defaults a setting's type fills in for a field left
/// out, as a language server's `env` is for one written without it — but
/// a key it lost is a key serde dropped, which is what the check is for.
fn survives(written: &serde_json::Value, kept: &serde_json::Value) -> bool {
    use serde_json::Value;
    match (written, kept) {
        (Value::Object(w), Value::Object(k)) => w
            .iter()
            .all(|(key, v)| k.get(key).is_some_and(|kv| survives(v, kv))),
        (Value::Array(w), Value::Array(k)) => {
            w.len() == k.len() && w.iter().zip(k).all(|(v, kv)| survives(v, kv))
        }
        _ => written == kept,
    }
}

/// Discover startup plugin directories and load every plugin found in them.
///
/// Extracted from `Editor::with_options` to keep the constructor readable:
/// this owns the whole "where do plugins live and how do we load them"
/// concern. Directory discovery walks (in priority order) the embedded set,
/// the user `plugins/` dir, package-manager installs, and bundle dirs from
/// the package scan. Loading then takes one of two paths:
///
/// * `defer_plugin_load` (async startup): submit each dir to the plugin
///   thread and let a forwarder thread translate the results into
///   `AsyncMessage`s the main loop applies later.
/// * otherwise (sync / test / server): load each dir inline, merge the
///   discovered plugin configs back into `config`, and write the aggregate
///   `.d.ts` declarations.
///
/// Returns the enabled plugins' manifests (`services::plugins::manifest`),
/// read synchronously on both load paths so the host can lay out for them
/// before the first frame. No-op when the plugin manager is inactive.
#[allow(clippy::too_many_arguments)]
fn load_startup_plugins(
    plugin_manager: &std::rc::Rc<RwLock<PluginManager>>,
    dir_context: &DirectoryContext,
    plugin_packages: &[fresh_core::plugin_source::PluginSource],
    config: &mut Config,
    #[cfg_attr(not(feature = "plugins"), allow(unused_variables))] async_bridge: &AsyncBridge,
    working_dir: &std::path::Path,
    enable_embedded_plugins: bool,
    defer_plugin_load: bool,
) -> HashMap<String, crate::services::plugins::manifest::PluginManifest> {
    if !plugin_manager.read().unwrap().is_active() {
        return HashMap::new();
    }
    let plugin_sources = crate::services::plugins::dirs::plugin_sources(
        &dir_context.config_dir,
        plugin_packages,
        enable_embedded_plugins,
    );

    if plugin_sources.is_empty() {
        tracing::debug!(
            "No plugins directory found next to executable or in working dir: {:?}",
            working_dir
        );
    }

    // Before any plugin (or a TypeScript server for an opened file) runs,
    // so the declarations file written after loading is never new to it.
    crate::init_script::ensure_plugin_declarations(&dir_context.config_dir);

    let manifests =
        crate::services::plugins::manifest::read_manifests(&plugin_sources, &config.plugins);

    if defer_plugin_load {
        // Async startup path: hand each dir + a trailing
        // ListPlugins request to the plugin thread now, return
        // before they finish, and let a forwarder thread
        // translate the responses into AsyncMessages that the
        // main loop applies via `process_async_messages`. The
        // plugin thread is FIFO, so submitting in this exact
        // order guarantees declarations cover only the startup
        // batch — init.ts and lifecycle hooks queue *after*
        // ListPlugins from main.rs after construction returns,
        // matching the original blocking behaviour.
        #[cfg(feature = "plugins")]
        {
            let bridge = async_bridge;
            let mut dir_receivers: Vec<(
                std::path::PathBuf,
                fresh_plugin_runtime::thread::oneshot::Receiver<
                    fresh_plugin_runtime::thread::PluginsDirLoadResult,
                >,
            )> = Vec::with_capacity(plugin_sources.len());
            for source in &plugin_sources {
                tracing::info!("Submitting async TypeScript plugin load for: {:?}", source);
                if let Some(rx) = plugin_manager
                    .read()
                    .unwrap()
                    .load_plugins_from_dir_with_config_request(source, &config.plugins)
                {
                    dir_receivers.push((source.dir().to_path_buf(), rx));
                }
            }
            let declarations_rx = if !dir_receivers.is_empty() {
                plugin_manager.read().unwrap().list_plugins_request()
            } else {
                None
            };
            if !dir_receivers.is_empty() {
                let sender = bridge.sender();
                std::thread::Builder::new()
                    .name("plugin-load-forwarder".to_string())
                    .spawn(move || {
                        for (dir, rx) in dir_receivers {
                            let load_start = std::time::Instant::now();
                            match rx.recv() {
                                Ok((errors, discovered_plugins)) => {
                                    tracing::info!(
                                        "Loaded TypeScript plugins from {:?} in {:?}",
                                        dir,
                                        load_start.elapsed()
                                    );
                                    drop(sender.send(
                                        crate::services::async_bridge::AsyncMessage::PluginsDirLoaded {
                                            dir,
                                            errors,
                                            discovered_plugins,
                                        },
                                    ));
                                }
                                Err(e) => {
                                    tracing::warn!(
                                        "plugin-load-forwarder: dir {:?} recv failed: {}",
                                        dir,
                                        e
                                    );
                                }
                            }
                        }
                        if let Some(rx) = declarations_rx {
                            match rx.recv() {
                                Ok(plugin_infos) => {
                                    let declarations: Vec<(String, String)> = plugin_infos
                                        .into_iter()
                                        .filter_map(|info| {
                                            info.declarations.map(|d| (info.name, d))
                                        })
                                        .collect();
                                    drop(sender.send(
                                        crate::services::async_bridge::AsyncMessage::PluginDeclarationsReady {
                                            declarations,
                                        },
                                    ));
                                }
                                Err(e) => {
                                    tracing::warn!(
                                        "plugin-load-forwarder: list_plugins recv failed: {}",
                                        e
                                    );
                                }
                            }
                        }
                    })
                    .ok();
            }
        }
    } else {
        // Synchronous (legacy / test) path. Used by `for_test`,
        // server, GUI: every other code path that wants the
        // editor fully constructed before the constructor
        // returns.
        for source in plugin_sources {
            tracing::info!("Loading TypeScript plugins from: {:?}", source);
            let load_start = std::time::Instant::now();
            let (errors, discovered_plugins) = plugin_manager
                .read()
                .unwrap()
                .load_plugins_from_dir_with_config(&source, &config.plugins);
            tracing::info!(
                "Loaded TypeScript plugins from {:?} in {:?}",
                source,
                load_start.elapsed()
            );

            // Merge discovered plugins into config
            // discovered_plugins already contains the merged config (saved enabled state + discovered path)
            for (name, plugin_config) in discovered_plugins {
                merge_discovered_plugin(&mut config.plugins, name, plugin_config);
            }

            if !errors.is_empty() {
                for err in &errors {
                    tracing::error!("TypeScript plugin load error: {}", err);
                }
                // In debug/test builds, panic to surface plugin loading errors
                #[cfg(debug_assertions)]
                panic!(
                    "TypeScript plugin loading failed with {} error(s): {}",
                    errors.len(),
                    errors.join("; ")
                );
            }
        }

        // Collect `.d.ts` emits from every loaded plugin into a
        // single aggregate under `<config_dir>/types/plugins.d.ts`.
        // This is what makes `getPluginApi("foo")` typed in the
        // user's init.ts without a hand-written cast — each plugin
        // that uses `declare global { interface FreshPluginRegistry }`
        // contributes its augmentation, and init.ts's tsconfig
        // picks the aggregate up via `files`.
        let declarations = plugin_manager.read().unwrap().plugin_declarations();
        crate::init_script::write_plugin_declarations(&dir_context.config_dir, &declarations);
    }
    manifests
}

/// Pre-built non-trivial inputs handed to [`Editor::from_parts`].
///
/// Everything in here either depends on external resources (filesystem,
/// config, plugins, themes, terminal dimensions, …) or is one of the
/// few editor-global fields a caller wants to control directly — most
/// notably the initial set of `windows`. Trivial fields (counters at
/// zero, empty collections, `None` options, registries built from
/// scratch with no dependencies) are filled in by the constructor.
///
/// The factory methods (`Editor::new`, `Editor::with_working_dir`,
/// `Editor::with_working_dir_opts`, `Editor::for_test`,
/// `Editor::with_options`) build a value of this type and pass it to
/// `Editor::from_parts`. No production code constructs `Editor`
/// without going through `from_parts`, so adding a field here forces
/// every factory to provide it.
pub(super) struct EditorParts {
    // Config / paths
    pub(super) config: Arc<Config>,
    pub(super) config_snapshot_anchor: Arc<Config>,
    pub(super) config_cached_json: Arc<serde_json::Value>,
    pub(super) user_config_raw: Arc<serde_json::Value>,
    pub(super) dir_context: DirectoryContext,
    pub(super) workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,

    // Themes
    pub(super) theme: Arc<RwLock<crate::view::theme::Theme>>,
    pub(super) theme_registry: Arc<crate::view::theme::ThemeRegistry>,
    pub(super) theme_cache: Arc<RwLock<HashMap<String, serde_json::Value>>>,

    // Grammar
    pub(super) grammar_registry: Arc<crate::primitives::grammar::GrammarRegistry>,
    pub(super) pending_grammars: Vec<PendingGrammar>,
    pub(super) needs_full_grammar_build: bool,

    // Keybindings + buffer-id allocation
    pub(super) keybindings: Arc<RwLock<KeybindingResolver>>,
    pub(super) buffer_id_alloc: crate::app::window_resources::BufferIdAllocator,
    pub(super) terminal_id_alloc: crate::services::terminal::TerminalIdAllocator,
    pub(super) graphics_host: crate::services::terminal::GraphicsHost,
    pub(super) terminal_colors: crate::services::terminal::TerminalColors,
    pub(super) next_buffer_id: usize,

    // Terminal
    pub(super) terminal_width: u16,
    pub(super) terminal_height: u16,
    pub(super) color_capability: crate::view::color_support::ColorCapability,

    // Async / IO
    pub(super) tokio_runtime: Option<crate::services::runtime::LiveRuntime>,
    pub(super) async_bridge: AsyncBridge,
    pub(super) local_filesystem: Arc<dyn FileSystem + Send + Sync>,

    // Chrome flags resolved from config

    // Windows — the whole point of the split: the factory builds these
    // (from disk persistence or a single seed window), the constructor
    // just installs them.
    pub(super) windows: HashMap<fresh_core::WindowId, crate::app::window::Window>,
    /// Persisted remote (SSH / kube) sessions discovered at boot, kept as
    /// authority-less descriptors rather than placeholder-authority shell
    /// windows. Promoted to real windows on first dive (after connect).
    pub(super) dormant_remote:
        HashMap<fresh_core::WindowId, crate::workspace_server::host::registry::PersistedWindow>,
    pub(super) active_window: fresh_core::WindowId,

    // Registries / managers
    pub(super) command_registry: Arc<RwLock<CommandRegistry>>,
    pub(super) edit_rules: Arc<RwLock<fresh_core::edit_rules::EditRuleRegistry>>,
    pub(super) quick_open_registry: QuickOpenRegistry,
    pub(super) plugin_manager: std::rc::Rc<RwLock<PluginManager>>,
    pub(super) recovery_service: Arc<std::sync::Mutex<RecoveryService>>,
    pub(super) mouse_capture: Arc<std::sync::atomic::AtomicBool>,
    pub(super) key_translator: crate::input::key_translator::KeyTranslator,
    pub(super) update_checker: Option<crate::services::release_checker::PeriodicUpdateChecker>,

    // Time
    pub(super) time_source: SharedTimeSource,

    // Persisted plugin global state (one map per plugin). Pulled from
    // `<data_dir>/orchestrator/state/<plugin>.json` by the
    // factory so plugins reading `getGlobalState(...)` on first tick
    // see the previous run's values without a separate
    // post-construction load step.
    pub(super) plugin_global_state: HashMap<String, HashMap<String, serde_json::Value>>,

    /// Per-plugin config schemas discovered from `<plugin>.schema.json` sidecars.
    pub(super) plugin_schemas: HashMap<String, serde_json::Value>,
    pub(super) session_languages: super::SessionLanguages,

    /// Editor-wide event broadcaster, shared with every WindowResources.
    pub(super) event_broadcaster: crate::model::control_event::EventBroadcaster,

    /// This editor is the one a bare `fresh` launched into. See
    /// [`Editor::orchestrator_mode`] for what it changes.
    pub(super) orchestrator_mode: bool,

    /// See [`Editor::file_launch`].
    pub(super) file_launch: bool,

    /// Whether every persisted workspace is already in `windows` (see
    /// [`Editor::ensure_all_workspaces_loaded`]).
    pub(super) all_workspaces_loaded: bool,
}

/// Load the per-window prompt-history rings (search / replace / goto-line)
/// from disk. A missing or unreadable file is not an error — it just yields
/// an empty ring.
fn load_prompt_histories(
    dir_context: &DirectoryContext,
) -> HashMap<String, crate::input::input_history::InputHistory> {
    let mut histories = HashMap::new();
    for history_name in super::workspace::GLOBAL_PROMPT_HISTORIES {
        let path = dir_context.prompt_history_path(history_name);
        let history = crate::input::input_history::InputHistory::load_from_file(&path)
            .unwrap_or_else(|e| {
                tracing::warn!("Failed to load {} history: {}", history_name, e);
                crate::input::input_history::InputHistory::new()
            });
        histories.insert(history_name.to_string(), history);
    }
    histories
}

/// The config of the project at `root`, if it can't go by that of the one at
/// `shared`: what a project's own config chooses to run is for that project
/// alone. `None` when they are one project, or neither chooses anything.
pub(crate) fn own_project_config(
    dir_context: &DirectoryContext,
    shared: &std::path::Path,
    root: &std::path::Path,
) -> Option<crate::config::Config> {
    let chooses = |root: &std::path::Path| {
        crate::config_io::ConfigResolver::new(dir_context.clone(), root.to_path_buf())
            .repo_config_needs_trust()
    };
    (shared != root && (chooses(shared) || chooses(root)))
        .then(|| crate::config::Config::load_with_layers(dir_context, root))
}

/// Build the inert "shell" windows for every persisted session *other than*
/// the active one, returning `(shells, dormant_remote)`.
///
/// Background (restored, non-active) windows are distinct projects and do NOT
/// inherit the active session's backend: a launch on another host is that
/// project's alone. Each shell
/// instead gets its own local authority — with its **own** per-session trust
/// scoped to its root — and `shell_resources` (which already carries a local
/// `fs_manager`) so its file explorer reads the host, not the active session's
/// remote/container backend.
///
/// Each shell's `splits` stays `None`; the first dive into it re-warms exactly
/// like a freshly created window.
pub(super) fn build_persisted_window_shells(
    persisted_env: Option<&crate::workspace_server::host::registry::PersistedWindows>,
    active_came_from_pick: bool,
    active_window_id: fresh_core::WindowId,
    width: u16,
    height: u16,
    dir_context: &DirectoryContext,
    #[cfg_attr(not(feature = "runtime"), allow(unused_variables))] workspace_server: &Arc<
        crate::workspace_server::host::orchestrator::Orchestrator,
    >,
    shell_resources: &crate::app::window_resources::WindowResources,
    config_root: &std::path::Path,
) -> (
    HashMap<fresh_core::WindowId, crate::app::window::Window>,
    HashMap<fresh_core::WindowId, crate::workspace_server::host::registry::PersistedWindow>,
) {
    let mut windows = HashMap::new();
    let mut dormant_remote = HashMap::new();
    let Some(env) = persisted_env else {
        return (windows, dormant_remote);
    };

    // The active window is the persisted entry of the same id when it came
    // from a real pick: that entry must NOT also become a shell. A base
    // synthesized because the pick found nothing has an id of its own, so
    // every entry here survives as an inactive shell (issue #2056
    // cross-project case).
    for ps in &env.windows {
        if active_came_from_pick && ps.id == active_window_id {
            continue;
        }
        // NOTE: co-tenants — several sessions may share one root (a tab
        // extracted into its own window over the same project). Every
        // persisted entry other than the active pick becomes its own shell,
        // *including* siblings rooted at the active window's directory. The
        // old "one session per directory" guard that dropped same-root
        // entries here is gone: it silently discarded a co-tenant on reboot
        // whenever the launch cwd hosted more than one window.
        let id = ps.id.clone();
        // Remote (SSH / kube) sessions are NOT built as windows here. A
        // `Window` must own its session's real authority, and a remote backend
        // doesn't exist until it connects — building one now would require a
        // dummy local-placeholder authority (the old shell), the "local
        // before, remote later" pattern that ran restored terminals on the
        // local host. Keep them as authority-less dormant descriptors instead:
        // listed in the dock (via the `WindowInfo` snapshot) and promoted to a
        // real window, born with the connected authority, on first dive (see
        // `bring_dormant_remote_online`).
        if matches!(
            ps.authority_spec,
            crate::services::authority::SessionAuthoritySpec::RemoteAgent(_)
        ) {
            dormant_remote.insert(id, ps.clone());
            continue;
        }
        let mut resources = shell_resources.clone();
        if let Some(own) = own_project_config(dir_context, config_root, &ps.root) {
            resources.config = Arc::new(own);
        }
        // This shell's own local authority, gated by its own per-session trust
        // + env (scoped to its root + project store) — never a clone of the
        // active session's handles.
        // `shell_resources.fs_manager` is the local host filesystem these
        // shells read through, so it's also what resolves a linked worktree
        // to the repo whose trust decision governs it.
        let shell_authority = crate::services::authority::Authority::local_scoped(
            crate::services::authority::SessionScope::for_workspace(
                shell_resources.fs_manager.filesystem().as_ref(),
                dir_context,
                &ps.root,
            ),
        );
        let connection = std::sync::Arc::new(crate::services::authority::Connection::plain(
            shell_authority,
        ));
        // A client of the editor's workspace server, as the active window
        // is.
        #[cfg(feature = "runtime")]
        let connection = crate::workspace_server::editor_client::serve(
            connection,
            workspace_server,
            &ps.root,
            &id,
            Some(&resources.config),
        );
        let mut shell = crate::app::window::Window::new(
            id.clone(),
            ps.label.clone(),
            ps.root.clone(),
            connection,
            resources,
        );
        shell.terminal_width = width;
        shell.terminal_height = height;
        shell.plugin_state = ps.plugin_state.clone();
        // Carry the session's backend spec so an unmaterialized background
        // remote session keeps its identity (and a later save doesn't clobber
        // it back to local). Its live authority stays the local placeholder
        // until reconnect — i.e. dormant.
        shell.authority_spec = ps.authority_spec.clone();
        windows.insert(id, shell);
    }

    (windows, dormant_remote)
}

/// The longest a `--diff` launch holds back the editor's frames waiting for
/// its view (see [`Editor::holds_launch_frames`]): past it, a plugin that
/// failed without saying so leaves the editor usable rather than blank.
pub const DIFF_LAUNCH_HOLD: std::time::Duration = std::time::Duration::from_secs(3);

impl Editor {
    /// Lightweight constructor. Takes the non-trivial editor-global
    /// resources via [`EditorParts`] and fills in every other field
    /// with its empty/default value. No I/O, no plugin loading, no
    /// disk reads happen here — that's all the factory's job
    /// ([`Editor::with_options`] and friends), so this method can
    /// also serve as a building block for narrowly-scoped tests that
    /// want to assemble an `Editor` from hand-built parts.
    ///
    /// Fields that need a `time_source` for their initial value
    /// (auto-revert timestamps, etc.) read it out of `parts` rather
    /// than capturing a new clock — so two editors built from the
    /// same parts agree on "now".
    pub(super) fn from_parts(parts: EditorParts) -> Self {
        // Held twice on purpose: the `Ui` reads and writes through it, and the
        // editor keeps a handle so it can forget a closed window's scope. See
        // `Editor::shell_store`.
        let shell_store = std::rc::Rc::new(fresh_ui::behavior::MemStore::new());
        let editor = Editor {
            seat_focus_depth: 0,
            perf_counters: Default::default(),
            #[cfg(feature = "plugins")]
            plugin_snapshot_dirty: true,
            #[cfg(feature = "plugins")]
            plugin_snapshot_liveness: 0,
            #[cfg(feature = "plugins")]
            detected_env_cache: None,
            // From parts (non-trivial):
            next_buffer_id: parts.next_buffer_id,
            buffer_id_alloc: parts.buffer_id_alloc,
            terminal_id_alloc: parts.terminal_id_alloc,
            graphics_host: parts.graphics_host,
            terminal_colors: parts.terminal_colors,
            host_colors: crate::services::terminal::HostColors::default(),
            terminal_images: crate::app::terminal_images::ImageCompositor::default(),
            graphics_output: Vec::new(),
            outer_terminal_graphics: false,
            outer_terminal_env: Vec::new(),
            graphics_probe: Default::default(),
            plugins_told_draws_pixels: false,
            frontend_graphics: false,
            last_framed_window: None,
            config: parts.config,
            config_snapshot_anchor: parts.config_snapshot_anchor,
            config_cached_json: parts.config_cached_json,
            user_config_raw: parts.user_config_raw,
            dir_context: parts.dir_context.clone(),
            workspace_server: parts.workspace_server,
            grammar_registry: parts.grammar_registry,
            pending_grammars: parts.pending_grammars,
            needs_full_grammar_build: parts.needs_full_grammar_build,
            theme: parts.theme,
            theme_before_preview: None,
            theme_registry: parts.theme_registry,
            theme_cache: parts.theme_cache,
            keybindings: parts.keybindings,
            terminal_width: parts.terminal_width,
            terminal_height: parts.terminal_height,
            last_layout_signature: None,
            last_announced_focus: None,
            last_announced_chrome: None,
            connections: crate::services::authority::ConnectionRegistry::new(),
            open_machines: std::collections::HashMap::new(),
            next_machine_id: 1,
            tokio_runtime: parts.tokio_runtime,
            async_bridge: Some(parts.async_bridge),
            paste_pending: std::collections::HashMap::new(),
            paste_slow_path_just_armed: false,
            paste_render_suppress_until: None,
            status_message_age: None,
            ctrl_h_explained: false,
            system_clipboard_reader: None,
            system_clipboard_probe: None,
            paste_inline_wait: None,
            plugin_buffer_versions: std::collections::HashMap::new(),
            local_filesystem: parts.local_filesystem,
            menu_state: crate::view::ui::MenuState::new(parts.dir_context.themes_dir()),
            windows: parts.windows,
            dormant_remote: parts.dormant_remote,
            preparing_windows: std::collections::HashMap::new(),
            remote_attach_inflight: std::collections::HashSet::new(),
            remote_attach_cancelled: std::collections::HashSet::new(),
            remote_attach_cancels: std::collections::HashMap::new(),
            active_window: parts.active_window,
            window_cycle_order: None,
            command_registry: parts.command_registry,
            edit_rules: parts.edit_rules,
            quick_open_registry: parts.quick_open_registry,
            lsp_uri_schemes: std::collections::HashSet::new(),
            plugin_manager: parts.plugin_manager,
            recovery_service: parts.recovery_service,
            mouse_capture: parts.mouse_capture,
            time_source: parts.time_source,
            color_capability: parts.color_capability,
            linux_console: false,
            update_checker: parts.update_checker,
            key_translator: parts.key_translator,

            // Trivial defaults (no external dependencies):
            remote_reconnect_forwarders: std::collections::HashSet::new(),
            remote_connected_cache: HashMap::new(),
            materialize_pending: std::collections::HashSet::new(),
            workspace_persistence_enabled: true,
            grammar_reload_pending: false,
            grammar_build_in_progress: false,
            pending_grammar_callbacks: Vec::new(),
            expanded_menus_cache: crate::view::ui::ExpandedMenusCache::default(),
            title_bar_want: None,
            title_bar_kept: None,
            ansi_background: None,
            ansi_background_path: None,
            background_fade: crate::primitives::ansi_background::DEFAULT_BACKGROUND_FADE,
            last_interaction_hook: None,
            clipboard: crate::services::clipboard::Clipboard::new(),
            should_quit: false,
            workspace_trust_seen: Default::default(),
            workspace_trust_question: Default::default(),
            should_detach: false,
            adopting_recovery: false,
            last_lock_sync: None,
            session_mode: false,
            software_cursor_only: false,
            outer_terminal: true,
            session_name: None,
            session_display_name: None,
            pending_escape_sequences: Vec::new(),
            bidi_arrow_key: false,
            last_window_title: None,
            pending_window_title: None,
            mode_registry: ModeRegistry::new(),
            remote_indicator_override: None,
            menus: crate::config::MenuConfig::translated(),
            background_process_handles: HashMap::new(),
            background_process_stdin: HashMap::new(),
            host_process_handles: HashMap::new(),
            buffer_images: Default::default(),
            skin_values: Default::default(),
            status_bar_token_registry: Mutex::new(HashMap::new()),
            plugin_schemas: std::sync::Arc::new(std::sync::RwLock::new(parts.plugin_schemas)),
            runtime_settings: RuntimeSettings::default(),
            session_languages: parts.session_languages,
            event_broadcaster: parts.event_broadcaster,
            orchestrator_mode: parts.orchestrator_mode,
            file_launch: parts.file_launch,
            stdin_launch: false,
            diff_launch: None,
            diff_launch_hold: None,
            all_workspaces_loaded: parts.all_workspaces_loaded,
            workspace_server_client: None,
            #[cfg(feature = "plugins")]
            line_targets: std::collections::HashMap::new(),
            plugin_context_menu_items: Vec::new(),
            #[cfg(feature = "plugins")]
            system_opener: crate::app::default_system_opener(),
            #[cfg(feature = "plugins")]
            pending_plugin_actions: Vec::new(),
            #[cfg(feature = "plugins")]
            plugin_render_requested: false,
            frame_requested: false,
            last_rendered_frame: None,
            #[cfg(feature = "plugins")]
            plugin_command_backlog: std::collections::VecDeque::new(),
            #[cfg(feature = "plugins")]
            pending_rendered_rows: Vec::new(),
            #[cfg(feature = "plugins")]
            drawn_text_panes: None,
            #[cfg(feature = "plugins")]
            grep_project_cancel: std::collections::HashMap::new(),
            open_buffer_searches: Vec::new(),
            #[cfg(feature = "plugins")]
            server_searches: Vec::new(),
            #[cfg(feature = "plugins")]
            next_server_search: 0,
            #[cfg(feature = "plugins")]
            plugin_timers: Vec::new(),
            macro_replay: None,
            #[cfg(feature = "plugins")]
            deferred_replay_input: std::collections::VecDeque::new(),
            #[cfg(feature = "plugins")]
            plugin_key_hold: None,
            #[cfg(feature = "plugins")]
            held_plugin_keys: std::collections::VecDeque::new(),
            #[cfg(feature = "plugins")]
            dispatching_key: false,
            #[cfg(feature = "plugins")]
            dispatching_prompt_opener: false,
            #[cfg(feature = "plugins")]
            suppress_macro_recording: false,
            #[cfg(feature = "plugins")]
            diff_baselines: crate::app::diff_baselines::BaselineStore::default(),
            #[cfg(feature = "plugins")]
            next_diff_baseline_id: 1,
            async_message_backlog: std::collections::VecDeque::new(),
            full_redraw_requested: false,
            shell_frame_status_bar: None,
            shell_hover: None,
            mouse_binding_cell: None,
            shell_store: shell_store.clone(),
            shell_ui: Some({
                let mut ui = fresh_ui::Ui::new();
                // The host's half of `Persisted`. Without a store the values
                // are per-element defaults and a window switch loses them,
                // which is the whole reason the window subtree is a scope.
                ui.set_store(shell_store);
                ui
            }),
            // Never laid out: the first input lays the tree out from the
            // description before it is routed (`lay_out_shell_if_stale`).
            shell_description_stale: true,
            shell_pointer_event: None,
            shell_key_event: None,
            page_anchors: HashMap::new(),
            page_reading: HashMap::new(),
            pane_mirrors: HashMap::new(),
            input_mode: None,
            suspend_requested: false,
            plugin_global_state: parts.plugin_global_state,
            // Boot-loaded state came *from* disk — nothing is dirty yet.
            plugin_global_dirty: HashMap::new(),
            warning_log: None,
            status_log_path: None,
            self_update_phase: crate::services::release_checker::SelfUpdatePhase::default(),
            self_update_terminal: None,
            self_update_output: None,
            #[cfg(feature = "plugins")]
            file_watcher_manager: crate::services::file_watcher::FileWatcherManager::new(),
            path_changes_for_test: Vec::new(),
            last_watch_response_for_test: None,
            preview_window_id: None,
            settings_state: None,
            calibration_wizard: None,
            // event_debug moved to Window
            keybinding_editor: None,
            stdin_stream: stdin_stream::StdinStream::default(),
            global_popups: crate::view::popup::PopupManager::new(),
            previous_cursor_screen_pos: None,
            hidden_caret: None,
            cursor_jump_animation: None,
            pending_wheel_scroll: None,
            drag_autoscroll: None,
            pending_vb_animations: Vec::new(),
            widget_registry: crate::widgets::WidgetRegistry::new(),
            floating_widget_panel: None,
            dock_covered: false,
            dock_passed_key_pending: false,
            dock: None,
            dock_reserved: false,
            dock_width_percent: None,
            dock_width_rule: crate::view::shell::frame::DockWidthRule::default(),
            dock_resizing: false,
            sidebar_sections: vec![sidebar::SidebarSection::explorer()],
            parked_sidebar_sections: Vec::new(),
            sidebar_placeholder_expiry: None,
            sidebar_layout_hints: std::collections::HashMap::new(),
            sidebar_drag: None,
            prose_drag: None,
            widget_drag: None,
            explorer_drag: None,
            explorer_move_preview: None,
            tree_move_previews: Vec::new(),
            board_motion: None,
            prose_reveal: std::cell::RefCell::new(HashMap::new()),
            tree_projections: std::cell::RefCell::new(HashMap::new()),
        };

        // The plugin per-window filesystem registry is populated on the first
        // `update_plugin_state_snapshot` (during startup, before any plugin
        // runs), so nothing to seed here.
        editor
    }

    /// Create a new editor with the given configuration and terminal dimensions
    /// Uses system directories for state (recovery, sessions, etc.)
    pub fn new(
        config: Config,
        width: u16,
        height: u16,
        workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
        dir_context: DirectoryContext,
        color_capability: crate::view::color_support::ColorCapability,
        filesystem: Arc<dyn FileSystem + Send + Sync>,
    ) -> AnyhowResult<Self> {
        Self::with_working_dir(
            config,
            width,
            height,
            None,
            workspace_server,
            dir_context,
            true,
            color_capability,
            filesystem,
        )
    }

    /// Create a new editor with an explicit working directory
    /// This is useful for testing with isolated temporary directories
    #[allow(clippy::too_many_arguments)]
    pub fn with_working_dir(
        config: Config,
        width: u16,
        height: u16,
        working_dir: Option<PathBuf>,
        workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
        dir_context: DirectoryContext,
        plugins_enabled: bool,
        color_capability: crate::view::color_support::ColorCapability,
        filesystem: Arc<dyn FileSystem + Send + Sync>,
    ) -> AnyhowResult<Self> {
        // Convenience constructor (tests, and any caller that only has a
        // filesystem to inject): the editor's real authority *is* a local one
        // backed by that filesystem. Build it here so the editor is still
        // constructed with the authority it runs under — production callers
        // that own a non-local authority pass it straight to
        // `with_working_dir_opts` instead.
        let connection = Self::local_connection(filesystem);
        Self::with_working_dir_opts(
            config,
            width,
            height,
            working_dir,
            workspace_server,
            dir_context,
            plugins_enabled,
            color_capability,
            connection,
            false,
            false,
            false,
        )
    }

    /// Like [`Self::with_working_dir`] but with `defer_plugin_load`
    /// exposed. When `true`, plugin loading is dispatched to the plugin
    /// thread and the constructor returns immediately; results arrive
    /// later via `AsyncMessage::PluginsDirLoaded` /
    /// `PluginDeclarationsReady` and are applied in `process_async_messages`.
    /// Used by the TUI startup path so the first frame draws without
    /// waiting on TS parse/transpile/register.
    ///
    /// `orchestrator_mode` says this editor is the one a bare `fresh`
    /// launched into (see [`crate::config::Config::auto_attach`]).
    /// It has to be a parameter rather than a read of `config`: the config
    /// field is the user's *preference*, while this is a property of the
    /// invocation — the preference can be on while the launch named a file,
    /// which is an ordinary launch.
    ///
    /// `file_launch` is the same kind of invocation property: the launch opens
    /// the files on its command line rather than a session (see
    /// [`Editor::file_launch`]).
    #[allow(clippy::too_many_arguments)]
    pub fn with_working_dir_opts(
        config: Config,
        width: u16,
        height: u16,
        working_dir: Option<PathBuf>,
        workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
        dir_context: DirectoryContext,
        plugins_enabled: bool,
        color_capability: crate::view::color_support::ColorCapability,
        connection: std::sync::Arc<crate::services::authority::Connection>,
        defer_plugin_load: bool,
        orchestrator_mode: bool,
        file_launch: bool,
    ) -> AnyhowResult<Self> {
        tracing::info!("Building default grammar registry...");
        let start = std::time::Instant::now();
        let mut grammar_registry = crate::primitives::grammar::GrammarRegistry::defaults_only();
        // Merge user config so find_by_path respects user globs/filenames
        // from the very first lookup, and load any `textmate_grammar` files
        // the config points at. `defaults_only` just built the Arc, so we're
        // the sole owner; the get_mut inside is guaranteed to succeed. Assert
        // rather than silently drop config — a failure here would leave the
        // user wondering why their `*.conf → bash` rule doesn't highlight.
        crate::primitives::grammar::GrammarRegistry::apply_languages(
            &mut grammar_registry,
            &config.languages,
        );
        crate::config::reload_indent_overrides(&config.languages);
        tracing::info!("Default grammar registry built in {:?}", start.elapsed());
        // Don't start background grammar build here — it's deferred to the
        // first flush_pending_grammars() call so that plugin-registered grammars
        // from the first event-loop tick are included in a single build.
        Self::with_options(
            config,
            width,
            height,
            working_dir,
            connection,
            plugins_enabled,
            true, // enable_embedded_plugins (production: always allow embedded fallback)
            workspace_server,
            dir_context,
            None,
            color_capability,
            grammar_registry,
            defer_plugin_load,
            orchestrator_mode,
            file_launch,
        )
    }

    /// Create a new editor for testing with custom backends
    ///
    /// By default uses empty grammar registry for fast initialization.
    /// Pass `Some(registry)` for tests that need syntax highlighting or shebang detection.
    ///
    /// `enable_plugins` controls whether the plugin runtime is active at all.
    /// `enable_embedded_plugins` separately gates the cargo-binstall embedded
    /// plugins fallback — tests that pre-populate `<config_dir>/plugins/` and
    /// want exact control over which plugins load can pass `false` here while
    /// keeping `enable_plugins = true`.
    #[allow(clippy::too_many_arguments)]
    pub fn for_test(
        config: Config,
        width: u16,
        height: u16,
        working_dir: Option<PathBuf>,
        workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
        dir_context: DirectoryContext,
        color_capability: crate::view::color_support::ColorCapability,
        filesystem: Arc<dyn FileSystem + Send + Sync>,
        time_source: Option<SharedTimeSource>,
        grammar_registry: Option<Arc<crate::primitives::grammar::GrammarRegistry>>,
        enable_plugins: bool,
        enable_embedded_plugins: bool,
        // A construction-time flag (see `Editor::orchestrator_mode`).
        orchestrator_mode: bool,
    ) -> AnyhowResult<Self> {
        let mut grammar_registry =
            grammar_registry.unwrap_or_else(crate::primitives::grammar::GrammarRegistry::empty);
        // Merge user `[languages]` config into the catalog — production code
        // does this at startup and again after the background grammar build,
        // tests need the same so config-declared grammars/extensions resolve
        // through `find_by_path`. Both call sites that feed into `for_test`
        // (`HarnessOptions::with_full_grammar_registry` and the default
        // `GrammarRegistry::empty()`) hand us the sole Arc owner.
        crate::primitives::grammar::GrammarRegistry::apply_languages(
            &mut grammar_registry,
            &config.languages,
        );
        crate::config::reload_indent_overrides(&config.languages);
        let connection = Self::local_connection(filesystem);
        let mut editor = Self::with_options(
            config,
            width,
            height,
            working_dir,
            connection,
            enable_plugins,
            enable_embedded_plugins,
            workspace_server,
            dir_context,
            time_source,
            color_capability,
            grammar_registry,
            false,
            orchestrator_mode,
            false,
        )?;
        // Tests typically have no async_bridge, so the deferred grammar build
        // would just drain pending_grammars and early-return. Skip it entirely.
        editor.needs_full_grammar_build = false;
        Ok(editor)
    }

    /// Build a local authority whose filesystem is the supplied one.
    ///
    /// The bridge for callers that only have a `FileSystem` to inject (the
    /// `new` / `with_working_dir` / `for_test` convenience constructors): a
    /// local-backed authority *is* the real authority such an editor runs
    /// under, so this is construction with the true authority, not a
    /// placeholder destined to be replaced. Carries a permissive trust and an
    /// inactive env provider — the defaults `Authority::local` uses for the
    /// host backend.
    fn local_authority_with_filesystem(
        filesystem: Arc<dyn FileSystem + Send + Sync>,
    ) -> crate::services::authority::Authority {
        let mut authority = crate::services::authority::Authority::local(
            Arc::new(crate::services::workspace_trust::WorkspaceTrust::permissive()),
            Arc::new(crate::services::env_provider::EnvProvider::inactive()),
        );
        authority.filesystem = filesystem;
        authority
    }

    /// The connection of a local editor on `filesystem` (its window makes
    /// it a client of the editor's workspace server).
    fn local_connection(
        filesystem: Arc<dyn FileSystem + Send + Sync>,
    ) -> Arc<crate::services::authority::Connection> {
        Arc::new(crate::services::authority::Connection::plain(
            Self::local_authority_with_filesystem(filesystem),
        ))
    }

    /// Create a new editor with custom options
    /// This is primarily used for testing with slow or mock backends
    /// to verify editor behavior under various I/O conditions
    #[allow(clippy::too_many_arguments)]
    fn with_options(
        mut config: Config,
        width: u16,
        height: u16,
        working_dir: Option<PathBuf>,
        connection: std::sync::Arc<crate::services::authority::Connection>,
        enable_plugins: bool,
        #[cfg_attr(not(feature = "embed-plugins"), allow(unused_variables))]
        enable_embedded_plugins: bool,
        workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
        dir_context: DirectoryContext,
        time_source: Option<SharedTimeSource>,
        color_capability: crate::view::color_support::ColorCapability,
        grammar_registry: Arc<crate::primitives::grammar::GrammarRegistry>,
        defer_plugin_load: bool,
        orchestrator_mode: bool,
        file_launch: bool,
    ) -> AnyhowResult<Self> {
        let mut t = InitTimer::start("Editor::with_options");
        // The editor is constructed with the *real* authority it will run
        // under — never a local placeholder that gets replaced later (that
        // left a window where, e.g., quick-open's `git ls-files` ran through
        // the local spawner while the filesystem was already remote). The
        // filesystem is derived from it; the spawner/long-running/terminal
        // ride along on `self.authority`.
        let filesystem = std::sync::Arc::clone(&connection.authority.filesystem);
        // Use provided time_source or default to RealTimeSource
        let time_source = time_source.unwrap_or_else(RealTimeSource::shared);
        tracing::info!("Editor::new called with width={}, height={}", width, height);

        // Use provided working_dir or capture from environment
        let working_dir = working_dir
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")));

        // The working directory as the boot authority's filesystem spells it,
        // the form every window root is kept in.
        let working_dir = crate::app::path_utils::path_key(&*filesystem, &working_dir);

        t.phase("preamble");
        // Load all themes into registry
        tracing::info!("Loading themes...");
        let theme_loader = crate::view::theme::ThemeLoader::new(dir_context.themes_dir());
        t.phase("ThemeLoader::new");
        // Scan installed packages (language packs + bundles) before plugin loading.
        // This replaces the JS loadInstalledPackages() — configs, grammars, plugin dirs,
        // and theme dirs are all collected here and applied synchronously.
        let scan_result =
            crate::services::packages::scan_installed_packages(&dir_context.config_dir);
        t.phase("scan_installed_packages");

        // Apply the packages' language and LSP configs (the user's config
        // takes priority), by the rule a reload re-applies them with.
        let session_languages = super::SessionLanguages::of_scan(&scan_result);
        session_languages.reapply(&mut config);

        let theme_registry = Arc::new(theme_loader.load_all(&scan_result.bundle_theme_dirs));
        t.phase("theme_loader.load_all");
        tracing::info!("Themes loaded");

        // Get active theme from registry, falling back to default if not found
        let theme_inner = theme_registry.get_cloned(&config.theme).unwrap_or_else(|| {
            tracing::warn!(
                "Theme '{}' not found, falling back to default theme",
                config.theme.0
            );
            theme_registry
                .get_cloned(&crate::config::ThemeName(
                    crate::view::theme::THEME_HIGH_CONTRAST.to_string(),
                ))
                .expect("Default theme must exist")
        });

        let theme = Arc::new(RwLock::new(theme_inner));

        t.phase("theme_setup");
        let keybindings = Arc::new(RwLock::new(KeybindingResolver::new(&config)));
        t.phase("keybindings");

        // Create an empty initial buffer
        let mut buffers = crate::app::window::WindowBuffers::new();
        let mut event_logs = HashMap::new();

        // Buffer IDs start at 1 (not 0) because the plugin API returns 0 to
        // mean "no active buffer" from getActiveBufferId().  JavaScript treats
        // 0 as falsy (`if (!bufferId)` would wrongly reject buffer 0), so
        // using 1-based IDs avoids this entire class of bugs in plugins.
        let buffer_id = BufferId(1);
        let mut state = EditorState::new(
            width,
            height,
            config.editor.large_file_threshold_bytes as usize,
            Arc::clone(&filesystem),
        );
        // Configure initial buffer settings from config
        state.apply_unnamed_buffer_config(&config);
        // Note: line_wrap_enabled is now stored in SplitViewState.viewport
        tracing::info!("EditorState created for buffer {:?}", buffer_id);
        buffers.insert(buffer_id, state, crate::app::window::Backing::NoFile);
        event_logs.insert(buffer_id, EventLog::new());

        // Create metadata for the initial empty buffer. After Step 0l
        // this lives on the base `Window`; we accumulate it locally and
        // hand it off when the window is constructed below.
        let mut buffer_metadata: HashMap<BufferId, BufferMetadata> = HashMap::new();
        buffer_metadata.insert(buffer_id, BufferMetadata::new());

        // Read orchestrator persistence (`windows.json` and
        // `state/*.json` under `<data_dir>/orchestrator/`)
        // before the LSP and base-window construction below.
        // Pulling persistence in here lets the factory build the
        // right windows up front: previously this ran from
        // `main.rs` after construction, so the freshly built
        // single-base window had to be torn down and replaced with
        // an inert shell — leaving the active window with
        // `splits = None` until something re-seeded it. Now the
        // factory picks the persisted active id/root, attaches the
        // seed buffer + LSP to it directly, and the constructor
        // sees a well-formed windows map.
        // Orchestrator persistence lives under the local `data_dir`, so it
        // must be read through the local filesystem — never the authority's
        // (which is the *remote* SSH backend on an SSH launch). Routing these
        // local-disk reads over SSH is both wrong (it queries the remote
        // host's copy of a local-machine question) and catastrophically slow
        // (one network round-trip per workspace file). The window content
        // below still flows through the authority filesystem; only this
        // editor-wide registry read is pinned local.
        let orchestrator_filesystem: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(crate::model::filesystem::StdFileSystem);
        tracing::debug!(
            data_dir = %dir_context.data_dir.display(),
            "editor_init: reading persisted windows env"
        );
        // The workspace registry is read only as far as this launch uses it:
        // every launch, Orchestrator mode included, reads just its own
        // directory's — the files named for it, so the cost does not grow
        // with the registry. A file launch restores
        // none of it, but its window still takes that workspace's identity,
        // so the dock never lists the directory twice. The rest is read the
        // first time something uses it (`Editor::ensure_all_workspaces_loaded`)
        // — with hundreds of workspace files, reading them all was most of a
        // plain `fresh FILE`'s startup.
        use crate::workspace_server::host::registry::WorkspaceScope;
        // Through the workspace server: its registry is this list.
        let persisted_env = workspace_server.registered(&working_dir, WorkspaceScope::LaunchDir);
        tracing::debug!("editor_init: reading persisted plugin state");
        let plugin_global_state = crate::app::plugin_global_state::read_persisted_plugin_state(
            orchestrator_filesystem.as_ref(),
            &dir_context.data_dir,
            &working_dir,
        );
        tracing::debug!("editor_init: persistence reads complete");

        // Reopen the session the user last used *in this project*, if
        // any — never a session from another project. Cross-project
        // restore is what dragged yesterday's directories/files into a
        // different project's window; `pick_active_window_for_cwd` only
        // ever returns a window rooted at `working_dir`, so launching
        // elsewhere can't pull this project's sessions in (and vice
        // versa). When the cwd has no sessions, fall back to a clean
        // base window (a new id, `base` set) at the launch cwd. This also keeps the LSP
        // / Open-Terminal default pointed at the launch cwd (issue
        // #2026).
        //
        // Orchestrator mode follows the same rule: a bare `fresh` opens the
        // directory you typed it in. It used to reopen the workspace used
        // last wherever that was, which with the dock closed left nothing on
        // screen to say you were somewhere else.
        let picked_active = crate::workspace_server::host::registry::pick_active_window_for_cwd(
            persisted_env.as_ref(),
            &working_dir,
            &connection.authority.machine,
        );
        let (active_window_id, _active_window_root) = picked_active
            .map(|w| (w.id.clone(), w.root.clone()))
            .unwrap_or_else(|| (fresh_core::WindowId::generate(), working_dir.clone()));

        t.phase("buffer_state");
        // Create Tokio runtime for async I/O (LSP, file watching, git, etc.)
        // Owned, not a bare `Handle`: everything that puts work on this
        // runtime holds a clone, so the runtime cannot go away underneath it
        // (see `services::runtime::LiveRuntime`).
        let tokio_runtime = crate::services::runtime::LiveRuntime::multi_thread(
            "editor-async",
            2, // Small pool for I/O tasks
        )
        .ok();
        t.phase("tokio_runtime");

        // Create editor-global async bridge for editor-scoped async
        // sources (plugin runtime callbacks, file-open dialog, etc.).
        // Per-window subsystems (LSP, terminal output, file-explorer
        // async expansion) flow through their owning window's
        // bridge instead — see `Window.bridge`.
        let async_bridge = AsyncBridge::new();
        let event_broadcaster = crate::model::control_event::EventBroadcaster::default();

        if tokio_runtime.is_none() {
            tracing::warn!("Failed to create Tokio runtime - async features disabled");
        }

        // The base window's LSP manager is built by `Window::new`
        // (rooted at the window's root, wired to its own bridge), just
        // like every other window — there is no special boot-time LSP
        // construction here anymore. See `build_window_lsp`.

        t.phase("lsp_setup");
        // Initialize split manager with the initial buffer
        let split_manager = SplitManager::new(buffer_id);

        // Initialize per-split view state for the initial split
        let mut split_view_states = HashMap::new();
        let initial_split_id = split_manager.active_split();
        let mut initial_view_state = SplitViewState::with_buffer(width, height, buffer_id);
        initial_view_state
            .buffer_tab_state_mut()
            .apply_config_defaults(crate::view::split::ViewConfigDefaults::from_editor_config(
                &config.editor,
            ));
        split_view_states.insert(initial_split_id, initial_view_state);

        // Initialize filesystem manager for file explorer
        let fs_manager = Arc::new(FsManager::new(Arc::clone(&filesystem)));

        // Initialize command registry (always available, used by both plugins and core)
        let command_registry = Arc::new(RwLock::new(CommandRegistry::new()));
        // Plugin-registered edit rules (Enter / Tab / Shift+Tab), shared by
        // every window.
        let edit_rules = Arc::new(RwLock::new(fresh_core::edit_rules::EditRuleRegistry::new()));

        // The authority is the *real* one this editor runs under, handed in
        // by the caller — not a local placeholder swapped out later. Every
        // backend-derived seam below (quick-open's file provider, the LSP
        // spawner, each window's `resources.authority`) is wired from it at
        // construction, so there is no window in which, e.g., quick-open's
        // `git ls-files` runs through a local spawner while the filesystem is
        // already remote.
        let process_spawner = Arc::clone(&connection.authority.programs().process_spawner);

        // Initialize Quick Open registry with all providers
        let mut quick_open_registry = QuickOpenRegistry::new();
        quick_open_registry.register(Box::new(FileProvider::new(
            Arc::clone(&filesystem),
            Arc::clone(&process_spawner),
            tokio_runtime.clone(),
            Some(async_bridge.sender()),
        )));
        quick_open_registry.set_file_visibility(config.file_explorer.show_hidden);
        quick_open_registry.set_file_include_gitignored(
            config.file_explorer.show_gitignored || !config.file_explorer.respect_gitignore,
        );
        quick_open_registry.set_file_ignore_patterns(&config.file_explorer.custom_ignore_patterns);
        quick_open_registry.register(Box::new(CommandProvider::new(
            Arc::clone(&command_registry),
            Arc::clone(&keybindings),
        )));
        quick_open_registry.register(Box::new(BufferProvider::new()));
        quick_open_registry.register(Box::new(GotoLineProvider::new()));

        // Build shared theme cache for plugin access
        let theme_cache = Arc::new(RwLock::new(theme_registry.to_json_map()));

        t.phase("split_quickopen_authority");
        // Initialize plugin manager (handles both enabled and disabled cases internally)
        let plugin_manager = std::rc::Rc::new(RwLock::new(PluginManager::new(
            enable_plugins,
            Arc::clone(&command_registry),
            dir_context.clone(),
            Arc::clone(&theme_cache),
            // Authority seed (repointed to the active window shortly after) and
            // the fixed local-host filesystem for `LocalPath` values.
            Arc::clone(&filesystem),
            Arc::clone(&orchestrator_filesystem),
        )));
        t.phase("PluginManager::new");

        // Update the plugin state snapshot with working_dir BEFORE loading plugins
        // This ensures plugins can call getCwd() correctly during initialization
        #[cfg(feature = "plugins")]
        if let Some(snapshot_handle) = plugin_manager.read().unwrap().state_snapshot_handle() {
            let mut snapshot = snapshot_handle.write().unwrap();
            snapshot.working_dir = working_dir.clone();
            // The window plugins load into: `editor.activeWindow()` names
            // it from their first line on.
            snapshot.active_window_id = Some(active_window_id.clone());
            // Pre-populate keybinding labels for the static built-in
            // keymap so `editor.getKeybindingLabel(action, context)`
            // works for actions that aren't behind a plugin-defined
            // buffer mode. Without this, a plugin asking
            // `getKeybindingLabel("cycle_live_grep_provider",
            // "prompt")` gets null even though Alt+P is bound, and
            // ends up hardcoding the key in its UI.
            populate_builtin_keybinding_labels(&mut snapshot, &keybindings);
            // Seed the snapshot's `config` view with the resolved
            // initial config so plugins reading
            // `editor.getPluginConfig()` (and the lower-level
            // `defineConfigX` snapshot-lookups) see user-set values
            // on their very first call. Without this seed the
            // synchronous test path runs plugin scripts BEFORE the
            // first `update_plugin_state_snapshot` tick, so a
            // preset `plugins.<name>.settings.<field>` is invisible
            // to the plugin until much later — defeating any
            // "react to user config at startup" pattern (e.g.
            // vi_mode's `autoStart`).
            if let Ok(json) = serde_json::to_value(&config) {
                snapshot.config = std::sync::Arc::new(json);
            }
        }

        // Plugin schemas populated lazily by plugins calling
        // `editor.definePluginConfig(...)` at load time. See
        // `handle_register_plugin_config_schema`.
        let plugin_schemas: HashMap<String, serde_json::Value> = HashMap::new();

        // Discover plugin directories and load every plugin (see the helper for
        // the discovery order and the async-vs-sync load paths).
        let plugin_manifests = load_startup_plugins(
            &plugin_manager,
            &dir_context,
            &scan_result.plugin_packages,
            &mut config,
            &async_bridge,
            &working_dir,
            enable_embedded_plugins,
            defer_plugin_load,
        );

        t.phase("plugin_loading");
        // Extract config values before moving config into the struct
        let recovery_enabled = config.editor.recovery_enabled;
        let check_for_updates = config.check_for_updates;

        // Start periodic update checker if enabled (also sends daily telemetry)
        let update_checker = if check_for_updates {
            tracing::debug!("Update checking enabled, starting periodic checker");
            Some(
                crate::services::release_checker::start_periodic_update_check(
                    // Honours $FRESH_RELEASES_URL so the indicator and the
                    // update it launches agree on where releases come from.
                    &crate::services::release_checker::releases_url(),
                    time_source.clone(),
                    dir_context.data_dir.clone(),
                ),
            )
        } else {
            tracing::debug!("Update checking disabled by config");
            None
        };

        // Cache raw user config at startup (to avoid re-reading file every frame)
        let user_config_raw = Config::read_user_config_raw(&dir_context, &working_dir);

        // Wrap config in Arc and pre-seed the snapshot mirror + JSON cache.
        // Doing this at construction means the strong count of the live
        // `config` Arc starts at 2 and stays there: every `Arc::make_mut`
        // call on `config` is forced to CoW, so no mutation path (direct or
        // via `config_mut()`) can leave `config_cached_json` referring to
        // stale memory.
        let config_arc = Arc::new(config);
        let config_cached_json =
            Arc::new(serde_json::to_value(&*config_arc).unwrap_or(serde_json::Value::Null));
        let config_snapshot_anchor = Arc::clone(&config_arc);

        // The buffer-id allocator starts at the same value as
        // `next_buffer_id`. Both are kept in sync by every allocation
        // path (`Editor::alloc_buffer_id` advances both); the allocator
        // is what gets cloned into every `Window` so handlers on
        // `impl Window` can mint ids without an `Editor` reference.
        let buffer_id_alloc = crate::app::window_resources::BufferIdAllocator::new(2);
        // One terminal-id sequence for the whole editor, shared into every
        // window's `TerminalManager`, so a bare `TerminalId` can't name a
        // terminal in two windows at once.
        let terminal_id_alloc = crate::services::terminal::TerminalIdAllocator::new();
        // Likewise one view of the outer terminal's graphics.
        let graphics_host = crate::services::terminal::GraphicsHost::new();
        let terminal_colors = crate::services::terminal::TerminalColors::new();

        // The local-host filesystem handle, shared with the base window's
        // `WindowResources` and the editor. Same `Arc` the orchestrator
        // persistence read above used — local state has one local backend.
        let local_filesystem = Arc::clone(&orchestrator_filesystem);

        // Hot-exit recovery service, shared (Arc<Mutex>) into every
        // `Window` via `WindowResources` so per-window restore/auto-save
        // can reach it without an active-window flip.
        let recovery_service = {
            let recovery_config = RecoveryConfig {
                enabled: recovery_enabled,
            };
            // One store whatever the launch mode, filed by each workspace's
            // root (see `services::recovery::store`).
            std::sync::Arc::new(std::sync::Mutex::new(RecoveryService::new(
                recovery_config,
                &dir_context.recovery_dir(),
            )))
        };

        // The single source of truth for terminal mouse capture, shared by
        // every window (mouse capture is one global terminal property, not a
        // per-window setting). Defaults to enabled, matching the always-on
        // capture that `TerminalModes::enable` turns on at startup; the real
        // TUI seeds it from the live terminal state right after construction
        // (see `Editor::set_mouse_capture`). #2504
        let mouse_capture = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(true));

        // Build the resource bundle every `Window` gets a clone of. The
        // base window receives one clone here; subsequent windows
        // (created via `Editor::create_window_at` or first-dive seeding
        // in `set_active_window`) reach back to `Editor::window_resources()`
        // for an equivalent bundle.
        let base_resources = crate::app::window_resources::WindowResources {
            config: Arc::clone(&config_arc),
            grammar_registry: Arc::clone(&grammar_registry),
            theme_registry: Arc::clone(&theme_registry),
            theme_cache: Arc::clone(&theme_cache),
            keybindings: Arc::clone(&keybindings),
            command_registry: Arc::clone(&command_registry),
            edit_rules: Arc::clone(&edit_rules),
            fs_manager: Arc::clone(&fs_manager),
            local_filesystem: Arc::clone(&local_filesystem),
            buffer_id_alloc: buffer_id_alloc.clone(),
            terminal_id_alloc: terminal_id_alloc.clone(),
            graphics_host: graphics_host.clone(),
            terminal_colors: terminal_colors.clone(),
            time_source: Arc::clone(&time_source),
            dir_context: dir_context.clone(),
            tokio_runtime: tokio_runtime.clone(),
            async_bridge: Some(async_bridge.clone()),
            plugin_manager: std::rc::Rc::clone(&plugin_manager),
            theme: Arc::clone(&theme),
            event_broadcaster: event_broadcaster.clone(),
            recovery_service: Arc::clone(&recovery_service),
            mouse_capture: Arc::clone(&mouse_capture),
        };

        // Build the active window — the one that holds the seed
        // buffer, the SplitManager, the LSP, and the
        // already-configured per-window bridge. Its label / root /
        // plugin state come from the persisted session we chose to
        // reopen (the last-used one for this cwd). When there was none
        // we boot a clean base: empty label, cwd root, no inherited
        // state. We deliberately key off the *picked* window, not a
        // lookup by `active_window_id`: a persisted window that merely
        // shares an id (a different project's old base) must not lend
        // its label/root/state to a clean base.
        let (active_label, active_root, active_plugin_state, active_authority_spec) = picked_active
            .map(|w| {
                (
                    w.label.clone(),
                    w.root.clone(),
                    w.plugin_state.clone(),
                    w.authority_spec.clone(),
                )
            })
            .unwrap_or_else(|| {
                (
                    String::new(),
                    working_dir.clone(),
                    HashMap::new(),
                    crate::services::authority::SessionAuthoritySpec::Local,
                )
            });
        // A plain `fresh ssh://…` (or `user@host:path`) launch installs a remote
        // authority but has no persisted window to carry a spec, so the default
        // above is `Local` — which left persistence and manual reconnect inert
        // for CLI remote sessions. Derive the real spec from the live authority
        // when the resolved one is `Local` but the backend isn't. Never
        // downgrades an already-remote spec (e.g. a restored dormant session
        // booted on a local placeholder), since that path is `RemoteAgent` here.
        let active_authority_spec = match active_authority_spec {
            crate::services::authority::SessionAuthoritySpec::Local => {
                connection.authority.session_spec()
            }
            spec => spec,
        };

        // The active window references the editor's boot connection, as a
        // client of the editor's workspace server: a container's too, whose
        // files are this computer's, until its plugin attaches it again.
        #[cfg(feature = "runtime")]
        let connection = crate::workspace_server::editor_client::serve(
            connection,
            &workspace_server,
            &active_root,
            &active_window_id,
            Some(&config_arc),
        );
        let mut active_win = crate::app::window::Window::new(
            active_window_id.clone(),
            active_label,
            active_root,
            connection,
            base_resources.clone(),
        );
        // Seed the window's terminal dimensions from the editor's
        // initial size — `Window::new` defaults to 80x24, which is
        // wrong for any harness that constructs the editor at a
        // different size (issue surfaces in
        // test_hidden_terminal_resyncs_pty_size_when_revealed).
        active_win.terminal_width = width;
        active_win.terminal_height = height;
        // Install the initial split layout. The LSP manager and per-
        // window bridge were already built by `Window::new` (rooted at
        // this window's root, wired together), so there's nothing to
        // hand off here — every window owns its manager by construction.
        active_win.buffers = buffers;
        active_win
            .buffers
            .set_splits((split_manager, split_view_states));
        active_win.buffer_metadata = buffer_metadata;
        active_win.event_logs = event_logs;
        active_win.plugin_state = active_plugin_state;
        active_win.authority_spec = active_authority_spec;
        // A clean-base launch (no pick) is the base window.
        active_win.base = picked_active.is_none();
        // Load prompt histories from disk for the active window.
        // Each window has its own prompt-history rings.
        active_win
            .prompt_histories
            .extend(load_prompt_histories(&dir_context));

        // Build the inert shells for every other persisted window. They share
        // every editor-global resource with the active window but get their
        // own local `fs_manager` (so a restored project's file explorer reads
        // the host, not the active session's remote/container backend) — and,
        // built inside the helper, their own per-session local authority. The
        // active window keeps the boot `authority` moved into it above. See
        // `build_persisted_window_shells` for the full rationale.
        let background_shell_resources = crate::app::window_resources::WindowResources {
            fs_manager: Arc::new(FsManager::new(Arc::new(
                crate::model::filesystem::StdFileSystem,
            ))),
            ..base_resources
        };
        let (mut windows, dormant_remote) = build_persisted_window_shells(
            persisted_env.as_ref(),
            picked_active.is_some(),
            active_window_id.clone(),
            width,
            height,
            &dir_context,
            &workspace_server,
            &background_shell_resources,
            &working_dir,
        );
        windows.insert(active_window_id.clone(), active_win);

        let key_translator = crate::input::key_translator::KeyTranslator::load_from_config_dir(
            &dir_context.config_dir,
        )
        .unwrap_or_default();

        let pending_grammars = scan_result
            .additional_grammars
            .iter()
            .map(|g| PendingGrammar {
                language: g.language.clone(),
                grammar_path: g.path.to_string_lossy().to_string(),
                extensions: g.extensions.clone(),
            })
            .collect();

        let parts = EditorParts {
            config: config_arc,
            config_snapshot_anchor,
            config_cached_json,
            user_config_raw: Arc::new(user_config_raw),
            dir_context: dir_context.clone(),
            workspace_server,
            theme,
            theme_registry,
            theme_cache,
            grammar_registry,
            pending_grammars,
            needs_full_grammar_build: true,
            keybindings,
            buffer_id_alloc: buffer_id_alloc.clone(),
            terminal_id_alloc: terminal_id_alloc.clone(),
            graphics_host,
            terminal_colors,
            next_buffer_id: 2,
            terminal_width: width,
            terminal_height: height,
            color_capability,
            tokio_runtime,
            async_bridge,
            local_filesystem: Arc::clone(&local_filesystem),
            windows,
            dormant_remote,
            active_window: active_window_id,
            command_registry,
            edit_rules,
            quick_open_registry,
            plugin_manager,
            recovery_service,
            mouse_capture,
            key_translator,
            update_checker,
            time_source: time_source.clone(),
            plugin_global_state,
            plugin_schemas,
            session_languages,
            event_broadcaster: event_broadcaster.clone(),
            orchestrator_mode,
            file_launch,
            // Only the launch directory's workspaces were read; the rest are
            // added the first time the dock or the picker lists workspaces
            // (`Editor::ensure_all_workspaces_loaded`).
            all_workspaces_loaded: false,
        };

        let mut editor = Editor::from_parts(parts);

        t.phase("editor_struct_assembly");
        editor.apply_startup_dock_chrome(&plugin_manifests);
        // Apply clipboard configuration
        editor.clipboard.apply_config(&editor.config.clipboard);

        // Seed splits/buffers for every persisted inactive window so they
        // render in preview surfaces (Orchestrator's WindowEmbed) before the
        // user first dives in. Without this, restored windows have
        // `splits == None` and paint blank in the preview pane. We also
        // catch the (rarer) inverse where splits is set but the buffer
        // map is empty — that combo is what hit the historic
        // "active buffer must be present" panic in render.
        let needs_seed: Vec<fresh_core::WindowId> = editor
            .windows
            .iter()
            .filter(|(_, s)| s.buffers.splits().is_none() || s.buffers.is_empty())
            .map(|(id, _)| (*id).clone())
            .collect();
        for id in needs_seed {
            if let Some((buf, state, metadata, event_log, mgr, vs)) =
                editor.build_fresh_layout_if_needed(id.clone())
            {
                if let Some(s) = editor.windows.get_mut(&id) {
                    s.buffers.set_splits((mgr, vs));
                    s.buffers
                        .insert(buf, state, crate::app::window::Backing::NoFile);
                    s.buffer_metadata.insert(buf, metadata);
                    s.event_logs.insert(buf, event_log);
                }
            }
        }

        // Lazy materialization: every non-active window keeps only its
        // empty seed layout for now and is restored from disk on first
        // dive/preview (see `materialize_window`). Only the foreground
        // (CLI-dir) window is restored eagerly, by the caller's
        // `try_restore_workspace`.
        editor.materialize_pending = editor
            .windows
            .keys()
            .filter(|id| **id != editor.active_window)
            .cloned()
            .collect();

        // Windows built before the registry existed hold connections it has not seen.
        editor.adopt_existing_window_connections();

        // Who reorders right-to-left text (the terminal the editor runs in
        // was told when it was set up; see `main`).
        crate::services::terminal_modes::set_bidi_reordering(editor.config.editor.bidi_reordering);

        // Where the panes are, before anything asks: a terminal opened before
        // the first frame is sized to its pane, and the snapshot below
        // carries the panes' rects. One `layout_only` of the frame, the
        // same pass the layout funnel runs.
        editor.refresh_pane_rects();

        #[cfg(feature = "plugins")]
        {
            editor.update_plugin_state_snapshot();
            if editor.plugin_manager.read().unwrap().is_active() {
                editor.plugin_manager.read().unwrap().run_hook(
                    "editor_initialized",
                    crate::services::plugins::hooks::HookArgs::EditorInitialized {},
                );
            }
        }
        t.phase("post_struct_hooks");
        t.finish();
        Ok(editor)
    }

    /// Get a reference to the event broadcaster
    pub fn event_broadcaster(&self) -> &crate::model::control_event::EventBroadcaster {
        &self.event_broadcaster
    }

    /// Whether this editor was launched by a bare `fresh` in Orchestrator
    /// mode.
    ///
    /// Nothing in the editor depends on it: that launch is a daemon, and
    /// the workspace, dock, file explorer and empty-workspace rules are the
    /// same as for any launch. Kept for plugins (`editor.orchestratorMode()`).
    pub fn orchestrator_mode(&self) -> bool {
        self.orchestrator_mode
    }

    /// Whether this editor was launched to open the files on its command
    /// line — `fresh FILE…` with `editor.skip_session_restore_when_files_passed`
    /// on (the default) and no `--restore`, or `fresh --simple` with or without
    /// files — rather than a session (a bare `fresh`, `fresh DIR`, a daemon). Decided by the invocation alone,
    /// like [`Editor::orchestrator_mode`].
    ///
    /// Such a launch is about those files: it neither reads nor writes the
    /// workspace or prompt history, brings back no other buffer's hot-exit
    /// content (the named files' own still comes back), and does not open
    /// the dock on its own. Hot exit, crash recovery and per-file cursor
    /// positions work as in any launch.
    pub fn file_launch(&self) -> bool {
        self.file_launch
    }

    /// Whether this launch opened piped standard input (`cmd | fresh`,
    /// `fresh -`). The piped content is what the launch is about, as the
    /// named files are for [`Editor::file_launch`], so startup pages stay out
    /// of its way; unlike a file launch it still restores the session.
    pub fn stdin_launch(&self) -> bool {
        self.stdin_launch
    }

    /// The two files of a `fresh --diff LEFT RIGHT` launch, if this is one.
    ///
    /// The editor doesn't open them: showing them side by side is a plugin's
    /// job (`compare_files.ts` reads this at `ready` through
    /// `editor.diffLaunch()` and opens both into the panels of one tab), so
    /// the view can be replaced without touching the command line.
    pub fn diff_launch(&self) -> Option<(&std::path::Path, &std::path::Path)> {
        self.diff_launch
            .as_ref()
            .map(|(left, right)| (left.as_path(), right.as_path()))
    }

    /// Record the files of a `--diff` launch. Call before
    /// [`Editor::fire_ready_hook`], which is when plugins look.
    ///
    /// Refreshes the plugin state snapshot so a `ready` handler reading
    /// `editor.diffLaunch()` sees the pair: the hook runs on the plugin
    /// thread and could otherwise beat the next frame's refresh.
    ///
    /// Also holds back the editor's frames until the plugin has the files on
    /// screen ([`Editor::holds_launch_frames`]).
    pub fn set_diff_launch(&mut self, left: std::path::PathBuf, right: std::path::PathBuf) {
        self.diff_launch = Some((left, right));
        self.diff_launch_hold = Some(std::time::Instant::now() + DIFF_LAUNCH_HOLD);
        #[cfg(feature = "plugins")]
        self.update_plugin_state_snapshot();
    }

    /// Whether the main loop should draw nothing yet: a `--diff` launch whose
    /// view isn't on screen.
    ///
    /// The editor starts with an empty buffer and the comparison replaces it
    /// once the plugins have loaded and the plugin showing it has opened and
    /// diffed both files — over half a second in which the first frames
    /// showed that empty buffer, then the files without their highlights.
    /// Holding the frames until the plugin says the view is complete
    /// (`editor.diffLaunchShown()`) makes the comparison the first thing
    /// drawn. A plugin that never says so holds them for at most
    /// [`DIFF_LAUNCH_HOLD`].
    pub fn holds_launch_frames(&self) -> bool {
        self.diff_launch_hold
            .is_some_and(|until| std::time::Instant::now() < until)
    }

    /// The `--diff` launch's view is on screen, or won't be: stop holding
    /// back frames.
    pub(crate) fn diff_launch_shown(&mut self) {
        self.diff_launch_hold = None;
    }

    /// Spawn a background thread to build the full grammar registry
    /// (embedded grammars, user grammars, language packs, and any plugin-registered grammars).
    /// Called on the first event-loop tick (via `flush_pending_grammars`) so that
    /// plugin grammars registered during init are included in a single build.
    pub(super) fn start_background_grammar_build(
        &mut self,
        additional: Vec<crate::primitives::grammar::GrammarSpec>,
        callback_ids: Vec<fresh_core::api::JsCallbackId>,
    ) {
        let Some(bridge) = &self.async_bridge else {
            return;
        };
        self.grammar_build_in_progress = true;
        let sender = bridge.sender();
        let config_dir = self.dir_context.config_dir.clone();
        tracing::info!(
            "Spawning background grammar build thread ({} plugin grammars)...",
            additional.len()
        );
        std::thread::Builder::new()
            .name("grammar-build".to_string())
            .spawn(move || {
                tracing::info!("[grammar-build] Thread started");
                let start = std::time::Instant::now();
                let registry = if additional.is_empty() {
                    crate::primitives::grammar::GrammarRegistry::for_editor(config_dir)
                } else {
                    crate::primitives::grammar::GrammarRegistry::for_editor_with_additional(
                        config_dir,
                        &additional,
                    )
                };
                tracing::info!("[grammar-build] Complete in {:?}", start.elapsed());
                drop(sender.send(
                    crate::services::async_bridge::AsyncMessage::GrammarRegistryBuilt {
                        registry,
                        callback_ids,
                    },
                ));
            })
            .ok();
    }

    // =========================================================================
    // init.ts / runtime-overlay surface (design docs §3–§6)
    // =========================================================================

    /// Auto-load `~/.config/fresh/init.ts` if present, through the existing
    /// plugin pipeline under the stable name `crate::init_script::INIT_PLUGIN_NAME`.
    ///
    /// Returns what happened, so a caller that has someone to answer —
    /// `editor.reloadInit()` from a script, and through it
    /// `fresh --cmd init reload` — can report the failure rather than only
    /// logging it. The interactive callers ignore the value; for them the
    /// status message this already sets is the report.
    pub fn load_init_script(&mut self, enabled: bool) -> crate::init_script::InitOutcome {
        use crate::init_script::{
            check, decide_load, describe, record_success, refresh_types_scaffolding, CheckSeverity,
            InitOutcome, LoadDecision,
        };

        let config_dir = self.dir_context.config_dir.clone();

        if enabled {
            // Refresh the types mirror from the embedded copy before anything
            // reads init.ts. Guarantees the declarations the user sees match
            // the running build — stale types would hide API drift.
            refresh_types_scaffolding(&config_dir);

            // Re-check init.ts right after the refresh so drift between the
            // user's script and the current API surface (at least syntax-level
            // fallout like unterminated blocks from a botched rename) shows up
            // in the log immediately rather than only at eval time.
            let report = check(&config_dir);
            if !report.ok {
                for d in &report.diagnostics {
                    let level = match d.severity {
                        CheckSeverity::Error => "error",
                        CheckSeverity::Warning => "warning",
                    };
                    tracing::warn!(
                        "init.ts pre-load {level} at {}:{}: {}",
                        d.line,
                        d.column,
                        d.message
                    );
                }
            }
        }

        let outcome = match decide_load(&config_dir, enabled) {
            LoadDecision::Skip(outcome) => outcome,
            LoadDecision::Load { source } => {
                if !self.plugin_manager.read().unwrap().is_active() {
                    InitOutcome::Failed {
                        message: "plugin runtime inactive (--no-plugins); init.ts cannot run"
                            .into(),
                    }
                } else {
                    match self.plugin_manager.read().unwrap().load_plugin_from_source(
                        &source,
                        crate::init_script::INIT_PLUGIN_NAME,
                        true,
                    ) {
                        Ok(()) => {
                            record_success(&config_dir);
                            InitOutcome::Loaded
                        }
                        Err(e) => InitOutcome::Failed {
                            message: format!("{e}"),
                        },
                    }
                }
            }
        };

        let summary = describe(&outcome);
        match &outcome {
            InitOutcome::NotFound | InitOutcome::Disabled => tracing::debug!("{}", summary),
            InitOutcome::Loaded => tracing::info!("{}", summary),
            InitOutcome::CrashFused { .. } | InitOutcome::Failed { .. } => {
                tracing::warn!("{}", summary);
                self.set_status_message(summary);
            }
        }
        outcome
    }

    /// Re-run init.ts because the user asked to (`init: Reload init.ts`,
    /// `editor.reloadInit()`, saving a macro into it). An explicit request
    /// clears the crash fuse first: the fuse only guards launches, and kept
    /// the reload of a fixed file skipped too (#3788).
    pub fn reload_init_script(&mut self) -> crate::init_script::InitOutcome {
        crate::init_script::reset_fuse(&self.dir_context.config_dir);
        self.load_init_script(true)
    }

    /// Non-blocking variant of [`Self::load_init_script`] for the TUI
    /// startup path. Does the synchronous pre-work (types scaffolding
    /// refresh, syntax check, fuse check), then either submits the
    /// `LoadPluginFromSource` request to the plugin thread and spawns a
    /// forwarder that translates the result into
    /// `AsyncMessage::PluginInitScriptLoaded`, or — for the `Skip(...)`
    /// outcomes — emits the message directly so the same async-dispatch
    /// handler logs and applies status. The request goes through the
    /// same FIFO channel as the startup plugin loads, so by the time the
    /// plugin thread evaluates init.ts every batch plugin has already
    /// finished — preserving the original load ordering.
    pub fn load_init_script_async(&mut self, enabled: bool) {
        use crate::init_script::{
            check, decide_load, refresh_types_scaffolding, CheckSeverity, InitOutcome, LoadDecision,
        };
        use crate::services::async_bridge::PluginInitScriptOutcome;

        let config_dir = self.dir_context.config_dir.clone();

        if enabled {
            refresh_types_scaffolding(&config_dir);
            let report = check(&config_dir);
            if !report.ok {
                for d in &report.diagnostics {
                    let level = match d.severity {
                        CheckSeverity::Error => "error",
                        CheckSeverity::Warning => "warning",
                    };
                    tracing::warn!(
                        "init.ts pre-load {level} at {}:{}: {}",
                        d.line,
                        d.column,
                        d.message
                    );
                }
            }
        }

        let outcome_now: Option<PluginInitScriptOutcome> = match decide_load(&config_dir, enabled) {
            LoadDecision::Skip(outcome) => Some(match outcome {
                InitOutcome::NotFound => PluginInitScriptOutcome::NotFound,
                InitOutcome::Disabled => PluginInitScriptOutcome::Disabled,
                InitOutcome::CrashFused { failures } => {
                    PluginInitScriptOutcome::CrashFused { failures }
                }
                // decide_load only returns these via Load; keep total to
                // satisfy the matcher.
                InitOutcome::Loaded => PluginInitScriptOutcome::Loaded,
                InitOutcome::Failed { message } => PluginInitScriptOutcome::Failed { message },
            }),
            LoadDecision::Load { source } => {
                if !self.plugin_manager.read().unwrap().is_active() {
                    Some(PluginInitScriptOutcome::Failed {
                        message: "plugin runtime inactive (--no-plugins); init.ts cannot run"
                            .into(),
                    })
                } else {
                    self.spawn_init_script_forwarder(source);
                    None
                }
            }
        };

        if let Some(outcome) = outcome_now {
            // Skip / fused / inactive paths: emit through the bridge so
            // the same handler runs them as the success path. Falls back
            // to direct application if the bridge is missing (test).
            if let Some(bridge) = &self.async_bridge {
                drop(bridge.sender().send(
                    crate::services::async_bridge::AsyncMessage::PluginInitScriptLoaded(outcome),
                ));
            } else {
                self.handle_plugin_init_script_loaded(outcome);
            }
        }
    }

    #[cfg(feature = "plugins")]
    fn spawn_init_script_forwarder(&self, source: String) {
        let Some(bridge) = &self.async_bridge else {
            return;
        };
        let Some(rx) = self
            .plugin_manager
            .read()
            .unwrap()
            .load_plugin_from_source_request(&source, crate::init_script::INIT_PLUGIN_NAME, true)
        else {
            return;
        };
        let sender = bridge.sender();
        std::thread::Builder::new()
            .name("plugin-init-forwarder".to_string())
            .spawn(move || {
                let outcome = match rx.recv() {
                    Ok(Ok(())) => crate::services::async_bridge::PluginInitScriptOutcome::Loaded,
                    Ok(Err(e)) => crate::services::async_bridge::PluginInitScriptOutcome::Failed {
                        message: format!("{e}"),
                    },
                    Err(e) => crate::services::async_bridge::PluginInitScriptOutcome::Failed {
                        message: format!("plugin thread closed: {e}"),
                    },
                };
                drop(sender.send(
                    crate::services::async_bridge::AsyncMessage::PluginInitScriptLoaded(outcome),
                ));
            })
            .ok();
    }

    #[cfg(not(feature = "plugins"))]
    fn spawn_init_script_forwarder(&self, _source: String) {}

    /// Handle `setSetting(path, value)`. Fire-and-forget: patches Config
    /// directly via JSON round-trip. No overlay, no per-plugin tracking,
    /// no revert on unload — same model as Neovim/VS Code/Emacs/Sublime.
    pub fn handle_set_setting(&mut self, path: String, value: serde_json::Value) {
        match with_setting(&self.config, &path, value.clone()) {
            Ok(new_config) => {
                // Remember the write so a config re-resolved from disk (a
                // Settings save, `reloadConfig()`) keeps it (#3791).
                self.runtime_settings
                    .set(json_pointer_for_dot_path(&path), value);
                let old_theme = self.config.theme.clone();
                // Through `set_config`, not a bare assignment: windows read a
                // copy of the config of their own (terminal shell, LSP, …),
                // and only `set_config` hands them the new one (#3712).
                self.set_config(new_config);
                // Buffers already open — files from the command line, a
                // restored session — resolved their wrap, gutter and tab
                // settings when they opened; re-resolve them as a Settings
                // save does, keeping per-buffer pins (#3788).
                self.refresh_open_buffer_settings_from_config();
                for window in self.windows.values_mut() {
                    window.resync_global_display_defaults();
                }
                self.invalidate_live_editor_layout_after_settings_save();
                if old_theme != self.config.theme {
                    if let Some(theme) = self.theme_registry.get_cloned(&self.config.theme) {
                        *self.theme.write().unwrap() = theme;
                        self.start_theme_transition_animation();
                    }
                }
                // Keep plugin-contributed bindings alive across the reload (#2307).
                self.keybindings
                    .write()
                    .unwrap()
                    .reload_from_config(&self.config);
                self.clipboard.apply_config(&self.config.clipboard);
                self.apply_lsp_config();
                {
                    let cfg = self.config.editor.clone();
                    let win = self.active_window_mut();
                    win.menu_bar_visible = cfg.show_menu_bar;
                    win.tab_bar_visible = cfg.show_tab_bar;
                    win.status_bar_visible = cfg.show_status_bar;
                    win.prompt_line_visible = cfg.show_prompt_line;
                }
                #[cfg(feature = "plugins")]
                self.update_plugin_state_snapshot();
            }
            Err(e) => {
                self.set_status_message(format!("setSetting({path}): {e}"));
            }
        }
    }

    /// Handle `saveSetting(path, value)`: apply it now *and* write it to the
    /// user's config file.
    ///
    /// The path arrives from a plugin as a dot string, so unlike every
    /// in-editor toggle (which names a CI-validated
    /// [`SettingKey`](crate::config_keys::SettingKey)) there is nothing to
    /// vouch for it at compile time. This does at runtime what the key's
    /// generated test does at build time: a document containing only this
    /// pointer must survive a round trip through
    /// [`PartialConfig`](crate::partial_config::PartialConfig), which is what
    /// the write path validates against. Without that check a typo'd path
    /// would write a key serde silently drops on the next load — the setting
    /// would appear to work until you restarted, which is the exact failure
    /// `config_keys` was built to kill.
    ///
    /// A refused write says so in the status bar rather than failing quietly:
    /// the plugin drew a control, the user clicked it, and "nothing happened"
    /// is the one outcome that teaches nothing.
    pub fn handle_save_setting(&mut self, path: String, value: serde_json::Value) {
        if grants_trust(&path) {
            self.set_status_message(format!(
                "saveSetting({path}): only the user can set workspace trust"
            ));
            return;
        }
        let pointer = json_pointer_for_dot_path(&path);
        if !pointer_is_a_real_setting(&path, &pointer, &value) {
            self.set_status_message(format!("saveSetting({path}): not a config setting"));
            return;
        }
        // In-memory first, so the caller's next `getConfig()` agrees with the
        // file whether or not the disk write succeeds. `handle_set_setting`
        // owns every consequence of a live config change (theme swap,
        // keybinding reload, chrome flags, plugin snapshot); duplicating any
        // of that here is how the two drift.
        self.handle_set_setting(path.clone(), value.clone());
        // The file holds it now; it no longer needs re-laying after a reload.
        self.runtime_settings.forget(&pointer);
        self.persist_config_pointer(&pointer, value);
    }

    /// Lay the session's in-memory config state back onto a config freshly
    /// resolved from disk: the languages of installed packs under the
    /// files' own (see `SessionLanguages`), the `setSetting` writes and
    /// plugins' `registerLanguageConfig` languages on top (see
    /// `RuntimeSettings`), then every plugin's declared `defineConfigX`
    /// defaults for fields the config leaves unset. None of it lives in any
    /// config file, so without this a Settings save or `reloadConfig()`
    /// drops them and `getPluginConfig()` returns only the user's overrides
    /// (#3791).
    ///
    /// `changed_pointers` are the JSON pointers the caller just wrote to
    /// disk: a `setSetting` value or registered language on (or under, or
    /// above) one of them is superseded by that newer, explicit change and
    /// is forgotten.
    pub(crate) fn reapply_session_config(
        &mut self,
        config: &mut crate::config::Config,
        changed_pointers: &[String],
    ) {
        let mut runtime = std::mem::take(&mut self.runtime_settings);
        self.lay_runtime_settings(config, &mut runtime, changed_pointers);
        self.runtime_settings = runtime;
    }

    /// [`Self::reapply_session_config`], with nothing newly on disk.
    pub(crate) fn lay_session_config(&self, config: &mut crate::config::Config) {
        self.lay_runtime_settings(config, &mut self.runtime_settings.clone(), &[]);
    }

    fn lay_runtime_settings(
        &self,
        config: &mut crate::config::Config,
        runtime: &mut RuntimeSettings,
        changed_pointers: &[String],
    ) {
        // Packs' languages first, so `setSetting` writes and registered
        // languages apply on top.
        self.session_languages.reapply(config);
        let defaults = self
            .plugin_schemas
            .read()
            .map(|schemas| declared_defaults(&schemas))
            .unwrap_or_default();
        lay_session_settings(config, runtime, &defaults, changed_pointers);
    }

    /// Append a single config field to a plugin's accumulated schema and
    /// pre-populate its default value. Each `defineConfigX(...)` call
    /// from the plugin's TS code fires one of these.
    ///
    /// On first call for a plugin we synthesise a fresh
    /// `{"type": "object", "properties": {}}` schema and grow it as more
    /// fields arrive. Re-registering the same `field_name` overwrites
    /// the previous definition (which is what we want on plugin
    /// reload — plugins re-run their `defineConfigX` calls).
    pub fn handle_add_plugin_config_field(
        &mut self,
        plugin_name: String,
        field_name: String,
        field_schema: serde_json::Value,
    ) {
        tracing::trace!(
            "Registering plugin config field: {}.{}",
            plugin_name,
            field_name
        );
        // Merge the new field into the existing accumulated schema (or a
        // fresh one), checked as every client's plugin host's is.
        let merged = {
            let schemas = self.plugin_schemas.read().ok();
            crate::plugin_schemas::with_config_field(
                schemas.as_ref().and_then(|m| m.get(&plugin_name)),
                &field_name,
                field_schema.clone(),
            )
        };
        let updated_schema = match merged {
            Ok(schema) => schema,
            Err(msg) => {
                // Field passed JS-side validation but somehow broke the full
                // schema — log and skip so we don't poison the registry.
                self.set_status_message(format!(
                    "defineConfig({}.{}): {}",
                    plugin_name, field_name, msg
                ));
                return;
            }
        };

        // Pre-populate the default for THIS field only.
        if let Some(default) = field_schema.get("default").cloned() {
            let cfg = std::sync::Arc::make_mut(&mut self.config);
            insert_plugin_setting_default(
                cfg,
                &plugin_name,
                &field_name,
                default,
                is_map_schema(&field_schema),
            );
        }

        if let Ok(mut schemas) = self.plugin_schemas.write() {
            schemas.insert(plugin_name, updated_schema);
        }

        #[cfg(feature = "plugins")]
        self.update_plugin_state_snapshot();
    }

    /// Apply the result of one async startup-batch directory load.
    /// Mirrors the per-iteration body of the legacy synchronous loop in
    /// `with_options`: merge discovered plugins into config, log errors,
    /// and panic in debug builds (the legacy behaviour).
    pub(crate) fn handle_plugins_dir_loaded(
        &mut self,
        dir: std::path::PathBuf,
        errors: Vec<String>,
        discovered_plugins: std::collections::HashMap<String, fresh_core::config::PluginConfig>,
    ) {
        if !discovered_plugins.is_empty() {
            let cfg = std::sync::Arc::make_mut(&mut self.config);
            for (name, plugin_config) in discovered_plugins {
                merge_discovered_plugin(&mut cfg.plugins, name, plugin_config);
            }
        }
        if !errors.is_empty() {
            for err in &errors {
                tracing::error!("TypeScript plugin load error: {}", err);
            }
            #[cfg(debug_assertions)]
            panic!(
                "TypeScript plugin loading failed for {:?} with {} error(s): {}",
                dir,
                errors.len(),
                errors.join("; ")
            );
            #[cfg(not(debug_assertions))]
            {
                let _ = dir;
            }
        }
    }

    /// Apply the declarations harvested at the end of the async startup
    /// batch. Mirrors the synchronous `plugin_declarations` +
    /// `write_plugin_declarations` pair in `with_options`.
    pub(crate) fn handle_plugin_declarations_ready(&self, declarations: Vec<(String, String)>) {
        crate::init_script::write_plugin_declarations(&self.dir_context.config_dir, &declarations);
    }

    /// Apply the result of the async `init.ts` load. Mirrors the trailing
    /// `match outcome { ... }` block of the legacy synchronous
    /// `load_init_script`.
    pub(crate) fn handle_plugin_init_script_loaded(
        &mut self,
        outcome: crate::services::async_bridge::PluginInitScriptOutcome,
    ) {
        use crate::init_script::{describe, record_success, InitOutcome};
        use crate::services::async_bridge::PluginInitScriptOutcome as O;
        let outcome = match outcome {
            O::NotFound => InitOutcome::NotFound,
            O::Disabled => InitOutcome::Disabled,
            O::CrashFused { failures } => InitOutcome::CrashFused { failures },
            O::Loaded => {
                record_success(&self.dir_context.config_dir);
                InitOutcome::Loaded
            }
            O::Failed { message } => InitOutcome::Failed { message },
        };
        let summary = describe(&outcome);
        match outcome {
            InitOutcome::NotFound | InitOutcome::Disabled => tracing::debug!("{}", summary),
            InitOutcome::Loaded => tracing::info!("{}", summary),
            InitOutcome::CrashFused { .. } | InitOutcome::Failed { .. } => {
                tracing::warn!("{}", summary);
                self.set_status_message(summary);
            }
        }
    }

    /// Fire the `plugins_loaded` hook (design M2, §3.3 phase 2).
    pub fn fire_plugins_loaded_hook(&self) {
        #[cfg(feature = "plugins")]
        if self.plugin_manager.read().unwrap().is_active() {
            self.plugin_manager.read().unwrap().run_hook(
                "plugins_loaded",
                crate::services::plugins::hooks::HookArgs::PluginsLoaded {},
            );
        }
    }

    /// Fire the `ready` hook (design M2, §3.3 phase 3).
    pub fn fire_ready_hook(&mut self) {
        #[cfg(feature = "plugins")]
        if self.plugin_manager.read().unwrap().is_active() {
            // Refresh the snapshot first so `ready` handlers see launch facts
            // set since the last frame (e.g. `stdinLaunch()` after a piped
            // buffer opened), as `fire_config_changed_hook` does.
            self.update_plugin_state_snapshot();
            self.plugin_manager
                .read()
                .unwrap()
                .run_hook("ready", crate::services::plugins::hooks::HookArgs::Ready {});
        }
        // `chrome_focus_changed` fires on change, and the first change was
        // announced before any plugin had loaded to hear it. Forgetting it
        // makes the next frame say again which region holds the keyboard,
        // so a plugin that starts with a guess ("editor") is corrected.
        self.last_announced_chrome = None;
    }

    /// Fire the `config_changed` hook after the effective config has
    /// been replaced (Settings-UI save, config reload from disk).
    ///
    /// Refreshes the plugin state snapshot *first* so a handler that
    /// re-reads `getConfig()` / `getPluginConfig()` observes the new
    /// values rather than the ones it just replaced — the snapshot
    /// reserializes lazily off the `Arc<Config>` pointer, so without
    /// this the hook would hand plugins a stale read. Mirrors the
    /// snapshot-then-hook order used by `trust_changed`.
    pub fn fire_config_changed_hook(&mut self) {
        #[cfg(feature = "plugins")]
        {
            if !self.plugin_manager.read().unwrap().is_active() {
                return;
            }
            self.update_plugin_state_snapshot();
            self.plugin_manager.read().unwrap().run_hook(
                "config_changed",
                crate::services::plugins::hooks::HookArgs::ConfigChanged {},
            );
        }
    }

    /// Test-only accessor for the current effective config.
    #[doc(hidden)]
    pub fn config_for_tests(&self) -> &crate::config::Config {
        &self.config
    }

    /// Test-only shim that dispatches an action through the normal path.
    #[doc(hidden)]
    pub fn dispatch_action_for_tests(&mut self, action: crate::input::keybindings::Action) {
        if let Err(e) = self.handle_action(action) {
            tracing::warn!("dispatch_action_for_tests: {e}");
        }
    }

    /// Test-only accessor for the keybinding resolver (issue #2307), so
    /// tests can register plugin-mode bindings and assert how they resolve
    /// after config-triggered resolver rebuilds.
    #[doc(hidden)]
    pub fn keybindings_for_tests(
        &self,
    ) -> std::sync::Arc<std::sync::RwLock<crate::input::keybindings::KeybindingResolver>> {
        self.keybindings.clone()
    }

    /// Test-only accessor for the split tree, so layout-shape
    /// regression tests can assert on the structure directly.
    #[doc(hidden)]
    pub fn split_manager_for_tests(&self) -> &crate::view::split::SplitManager {
        self.active_window().split_manager()
    }

    /// Test-only accessor for a leaf's `SplitViewState`, so tab-list
    /// regression tests can verify which buffers are open in a given
    /// pane (the dock should only contain the buffer the user
    /// actually asked for, not phantom placeholders).
    #[doc(hidden)]
    pub fn split_view_state_for_tests(
        &self,
        leaf: crate::model::event::LeafId,
    ) -> Option<&crate::view::split::SplitViewState> {
        self.active_window().split_view_states().get(&leaf)
    }

    /// Refresh the plugin-readable keybinding-label snapshot from
    /// the current keymap. Call this whenever a plugin is about to
    /// surface key hints in its UI (overlay headers, tooltips,
    /// menus) so the user's most-recent rebinds are reflected.
    ///
    /// Cheap — walks every typed `Action` × ~9 contexts; runs in
    /// well under a millisecond on this hardware. Cheaper than
    /// adding refresh hooks to every keymap-mutation site.
    #[cfg(feature = "plugins")]
    pub(crate) fn refresh_keybinding_labels_snapshot(&self) {
        if let Some(snapshot_handle) = self.plugin_manager.read().unwrap().state_snapshot_handle() {
            if let Ok(mut snapshot) = snapshot_handle.write() {
                populate_builtin_keybinding_labels(&mut snapshot, &self.keybindings);
            }
        }
    }
}

/// Walk every typed `Action` and the contexts most relevant to UI
/// labels (`Normal`, `Prompt`, `Popup`, `FileExplorer`,
/// `CompositeBuffer`, `Settings`, `Terminal`), and populate the
/// snapshot's `keybinding_labels` map with `<action>\0<context>` →
/// formatted label (e.g. `"cycle_live_grep_provider\0prompt"` →
/// `"Alt+P"`). The plugin-side `editor.getKeybindingLabel(action,
/// mode)` API reads from this map, so plugins displaying hints in
/// their UIs (overlay headers, status messages) can look up the
/// user's *actual* binding rather than hardcoding a key string.
///
/// Each plugin mode's actions are labelled under the mode's name
/// (`<action>\0<mode>`), from the keys that run them in it.
///
/// It runs at startup, when a plugin defines a mode, when a plugin opens a
/// prompt, and when the config (so the keymap) is reloaded.
#[cfg(feature = "plugins")]
fn populate_builtin_keybinding_labels(
    snapshot: &mut crate::services::plugins::api::EditorStateSnapshot,
    keybindings: &std::sync::Arc<std::sync::RwLock<crate::input::keybindings::KeybindingResolver>>,
) {
    let Ok(resolver) = keybindings.read() else {
        return;
    };
    // Rebuilt whole, so a re-populate after the user un-binds an action
    // drops its label rather than leaving the old key visible.
    snapshot.keybinding_labels.clear();
    for (action_name, context, label) in resolver.action_labels() {
        snapshot
            .keybinding_labels
            .insert(format!("{action_name}\0{context}"), label);
    }
    // A plugin mode's actions, under the mode's name: the key that runs
    // each there, the user's own binding for the mode over the plugin's.
    for (mode, action_name, label) in resolver.mode_action_labels() {
        snapshot
            .keybinding_labels
            .insert(format!("{action_name}\0{mode}"), label);
    }
}

#[cfg(test)]
mod runtime_settings_tests {
    use super::{json_pointer, RuntimeSettings};
    use crate::config::{Config, LanguageConfig};

    /// What `registerLanguageConfig` keeps for `id`: the whole entry, with
    /// an edit rule and a tab size.
    fn registered(id: &str, tab_size: usize) -> (String, serde_json::Value) {
        let pack: fresh_core::api::LanguagePackConfig = serde_json::from_value(serde_json::json!({
            "tabSize": tab_size,
            "editRules": [{ "on": "newline", "before": "^(;+ )", "insert": "\n$1" }]
        }))
        .unwrap();
        let language = LanguageConfig::from_pack(id, pack);
        (
            json_pointer(["languages", id]),
            serde_json::to_value(&language).unwrap(),
        )
    }

    /// A registered language is forgotten once the user saves its entry —
    /// or anything above it, which replaces it — and kept through a save of
    /// anything else.
    #[test]
    fn a_save_at_or_above_a_registered_language_forgets_it() {
        for (changed, kept) in [
            ("/languages/other", true),
            ("/editor/tab_size", true),
            ("/languages/mylang/tab_size", false),
            ("/languages/mylang", false),
            ("/languages", false),
        ] {
            let mut settings = RuntimeSettings::default();
            let (pointer, value) = registered("mylang", 3);
            settings.set(pointer, value);
            let mut config = Config::default();
            settings.reapply(&mut config, &[changed.to_string()]);
            assert_eq!(
                config.languages.contains_key("mylang"),
                kept,
                "{changed}: laid back on"
            );
            let mut config = Config::default();
            settings.reapply(&mut config, &[]);
            assert_eq!(
                config.languages.contains_key("mylang"),
                kept,
                "{changed}: still remembered"
            );
        }
    }

    /// A registered language survives the JSON round trip a re-resolved
    /// config takes — its edit rules recompiled from how they serialize —
    /// also under an id a dot path can't name.
    #[test]
    fn a_registered_language_is_laid_back_whole() {
        for id in ["mylang", "my.lang", "a/b~c"] {
            let mut settings = RuntimeSettings::default();
            let (pointer, value) = registered(id, 3);
            settings.set(pointer, value);
            let mut config = Config::default();
            settings.reapply(&mut config, &[]);
            let language = &config.languages[id];
            assert_eq!(language.tab_size, Some(3), "{id}");
            assert_eq!(language.edit_rules.len(), 1, "{id}");
            assert_eq!(
                language.edit_rules[0].rule().before.as_deref(),
                Some("^(;+ )"),
                "{id}"
            );
        }
    }

    /// Registered languages and `setSetting` writes are laid back in the
    /// order they were made: a write into the language's entry applies on
    /// top of the registration before it, and a registration after it
    /// replaces the entry, write and all.
    #[test]
    fn runtime_settings_apply_in_call_order() {
        let mut settings = RuntimeSettings::default();
        let (pointer, value) = registered("mylang", 3);
        settings.set(pointer.clone(), value.clone());
        settings.set(
            super::json_pointer_for_dot_path("languages.mylang.tab_size"),
            serde_json::json!(5),
        );
        let mut config = Config::default();
        settings.reapply(&mut config, &[]);
        assert_eq!(config.languages["mylang"].tab_size, Some(5));

        settings.set(pointer, value);
        let mut config = Config::default();
        settings.reapply(&mut config, &[]);
        assert_eq!(config.languages["mylang"].tab_size, Some(3));
    }
}

#[cfg(test)]
mod discovered_plugin_tests {
    use super::{insert_plugin_setting_default, merge_discovered_plugin};
    use crate::config::Config;
    use fresh_core::config::PluginConfig;
    use serde_json::json;

    /// A map setting the user changed one entry of keeps its built-in
    /// entries when the plugin's directory load lands after the plugin
    /// declared the map: the load's copy of the settings predates them.
    #[test]
    fn a_directory_load_keeps_the_declared_defaults() {
        let user = json!({ "tools": { "mine": { "command": "x" } } });
        let mut config = Config::default();
        config.plugins.insert(
            "p".into(),
            PluginConfig {
                enabled: true,
                path: None,
                settings: user.clone(),
            },
        );
        let snapshot = config.plugins["p"].clone();
        insert_plugin_setting_default(
            &mut config,
            "p",
            "tools",
            json!({ "built": { "command": "y" } }),
            true,
        );
        merge_discovered_plugin(
            &mut config.plugins,
            "p".into(),
            PluginConfig {
                path: Some("/plugins/p.ts".into()),
                ..snapshot
            },
        );
        let p = &config.plugins["p"];
        assert_eq!(p.path, Some("/plugins/p.ts".into()));
        assert_eq!(
            p.settings["tools"],
            json!({ "mine": { "command": "x" }, "built": { "command": "y" } })
        );
    }
}

#[cfg(test)]
mod save_setting_tests {
    use super::{json_pointer_for_dot_path, pointer_is_a_real_setting};
    use serde_json::json;

    fn real(path: &str, value: serde_json::Value) -> bool {
        pointer_is_a_real_setting(path, &json_pointer_for_dot_path(path), &value)
    }

    /// A language's servers written with only the fields that matter: the
    /// rest are their defaults when read back, and the write is a setting
    /// (a spell checker added beside a language's server is written so).
    #[test]
    fn a_setting_written_without_its_default_fields_is_one() {
        assert!(real(
            "lsp.markdown",
            json!([{ "command": "harper-ls", "args": ["--stdio"], "name": "Harper",
                     "only_features": ["diagnostics", "code_action"] }])
        ));
        assert!(real("editor.tab_size", json!(2)));
    }

    /// What serde would drop is still refused: an unknown setting, and an
    /// unknown key inside a known one.
    #[test]
    fn what_reading_back_would_lose_is_not_a_setting() {
        assert!(!real("editor.no_such_setting", json!(true)));
        assert!(!real(
            "lsp.markdown",
            json!([{ "command": "x", "comand": "y" }])
        ));
        assert!(!real("editor.tab_size", json!("two")));
    }
}
