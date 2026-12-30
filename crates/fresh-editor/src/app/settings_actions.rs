//! Settings modal UI operations for the Editor.
//!
//! This module contains all methods related to the settings modal:
//! - Opening/closing the settings modal
//! - Saving settings to config
//! - Navigation (up/down)
//! - Activating/toggling settings
//! - Incrementing/decrementing numeric values

use crate::config::Config;
use crate::config_io::{ConfigLayer, ConfigResolver};
use crate::types::LspServerConfig;
use anyhow::Result as AnyhowResult;
use fresh_editor_core::model::host_path::AsHostPath;
use fresh_i18n::t;

use super::Editor;

impl Editor {
    /// Hand the language servers' settings to the active window's LSP
    /// manager: whether servers run at all, each language's servers and the
    /// universal ones. A server a change adds starts as its file is opened
    /// (or by `restartLspForLanguage`); one it removes keeps running until
    /// restarted. Every path that changes the config calls this: a Settings
    /// save, a config reload, a plugin's `setSetting` or `saveSetting`.
    pub(crate) fn apply_lsp_config(&mut self) {
        let __active_id = self.active_window.clone();
        if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
            lsp.set_globally_enabled(self.config.lsp_enabled);
            for (language, lsp_configs) in &self.config.lsp {
                lsp.set_language_configs(language.clone(), lsp_configs.as_slice().to_vec());
            }
            // Configure universal (global) LSP servers
            let universal_servers: Vec<LspServerConfig> = self
                .config
                .universal_lsp
                .values()
                .flat_map(|lc| lc.as_slice().to_vec())
                .filter(|c| c.enabled)
                .collect();
            lsp.set_universal_configs(universal_servers);
        }
    }

    /// Open the settings modal
    pub fn open_settings(&mut self) {
        // Include schema at compile time
        const SCHEMA_JSON: &str = include_str!("../../plugins/config-schema.json");

        // Snapshot of plugin-provided schemas to inject as a
        // "Plugin Settings" category — clone the map so we can drop
        // the read lock before constructing SettingsState. Rebuilt on
        // every open so plugins that lazily register their schemas
        // after startup (or via Reload Plugin) show up without
        // requiring a full editor restart.
        let plugin_schemas = self.plugin_schemas.read().unwrap().clone();

        match crate::view::settings::SettingsState::new_with_plugin_schemas(
            SCHEMA_JSON,
            &self.config,
            &plugin_schemas,
        ) {
            Ok(mut state) => {
                // Load layer sources to show where each setting value comes from
                let resolver =
                    ConfigResolver::new(self.dir_context.clone(), self.working_dir().to_path_buf());
                if let Ok(sources) = resolver.get_layer_sources() {
                    state.set_layer_sources(sources);
                }
                state.set_project_settings_off(!resolver.folder_is_trusted());
                // Snapshot plugin-registered status-bar tokens for the dual-list picker.
                let tokens = self.status_bar_token_registry.lock().unwrap().clone();
                state.set_status_bar_tokens(tokens);
                // Populate the theme dropdown from the live registry — the same
                // list "Select Theme" shows (built-ins + user themes, same
                // order), so the two never drift (#2738).
                let theme_options = self
                    .theme_registry
                    .settings_theme_options()
                    .into_iter()
                    .map(
                        |(display, value)| crate::view::settings::items::ThemeOption {
                            display,
                            value,
                        },
                    )
                    .collect();
                state.set_theme_options(theme_options);
                state.show();
                self.settings_state = Some(state);
            }
            Err(e) => {
                self.set_status_message(
                    t!("settings.failed_to_open", error = e.to_string()).to_string(),
                );
            }
        }
    }

    /// Close the settings modal
    ///
    /// If `save` is true and there are changes, they will be applied first.
    pub fn close_settings(&mut self, save: bool) {
        if save {
            self.save_settings();
        }
        if let Some(ref mut state) = self.settings_state {
            if !save && state.has_changes() {
                // Discard changes
                state.discard_changes();
            }
            state.hide();
        }
    }

    /// Save the settings from the modal to config
    pub fn save_settings(&mut self) {
        let old_theme = self.config.theme.clone();
        let old_locale = self.config.locale.clone();
        let old_plugins = self.config.plugins.clone();
        let old_bidi = self.config.editor.bidi_reordering;
        #[cfg(windows)]
        let old_mouse_hover = self.config.editor.mouse_hover_enabled;

        // Get target layer, new config, and the actual changes made
        let (target_layer, new_config, pending_changes, pending_deletions) = {
            if let Some(ref state) = self.settings_state {
                if !state.has_changes() {
                    return;
                }
                match state.apply_changes(&self.config) {
                    Ok(config) => (
                        state.target_layer,
                        config,
                        state.pending_changes.clone(),
                        state.pending_deletions.clone(),
                    ),
                    Err(e) => {
                        self.set_status_message(
                            t!("settings.failed_to_apply", error = e.to_string()).to_string(),
                        );
                        return;
                    }
                }
            } else {
                return;
            }
        };

        // Apply the new config
        self.set_config(new_config.clone());

        // Refresh cached raw user config for plugins
        self.set_user_config_raw(Config::read_user_config_raw(
            &self.dir_context,
            self.working_dir(),
        ));

        // Apply runtime changes
        if old_bidi != self.config.editor.bidi_reordering {
            self.set_bidi_reordering(self.config.editor.bidi_reordering);
        }
        if old_theme != self.config.theme {
            if let Some(theme) = self.theme_registry.get_cloned(&self.config.theme) {
                *self.theme.write().unwrap() = theme;
                self.start_theme_transition_animation();
                tracing::info!("Theme changed to '{}'", self.config.theme.0);
            } else {
                tracing::error!("Theme '{}' not found", self.config.theme.0);
                self.set_status_message(format!("Theme '{}' not found", self.config.theme.0));
            }
        }

        // Apply locale change at runtime
        if old_locale != self.config.locale {
            let locale_owned = self.config.locale.as_option().map(|s| s.to_string());
            if let Some(locale) = locale_owned {
                crate::i18n::set_locale(&locale);
                // Regenerate menus with the new locale
                self.set_menus(crate::config::MenuConfig::translated());
                tracing::info!("Locale changed to '{}'", locale);
            } else {
                // Auto-detect from environment
                crate::i18n::init();
                self.set_menus(crate::config::MenuConfig::translated());
                tracing::info!("Locale reset to auto-detect");
            }
            // Refresh command palette commands with new locale
            if let Ok(mut registry) = self.command_registry.write() {
                registry.refresh_builtin_commands();
            }
        }

        // Handle plugin enable/disable changes
        self.apply_plugin_config_changes(&old_plugins);

        // Update keybindings, keeping plugin-contributed bindings (#2307).
        self.keybindings
            .write()
            .unwrap()
            .reload_from_config(&self.config);

        self.apply_lsp_config();

        for window in self.windows.values_mut() {
            window.resync_global_display_defaults();
        }
        // `rulers` has no override and no view that opts out, so it goes to
        // every view state — including the ones the sweep above skips.
        let rulers = self.config.editor.rulers.clone();
        for window in self.windows.values_mut() {
            if let Some(view_states) = window.buffers.split_view_states_mut() {
                for view_state in view_states.values_mut() {
                    for (_, buf_state) in view_state.buffer_states_mut() {
                        buf_state.rulers = rulers.clone();
                    }
                }
            }
        }

        // Apply bar visibility changes immediately
        self.active_window_mut().menu_bar_visible = self.config.editor.show_menu_bar;
        self.active_window_mut().tab_bar_visible = self.config.editor.show_tab_bar;
        self.active_window_mut().status_bar_visible = self.config.editor.show_status_bar;
        self.active_window_mut().prompt_line_visible = self.config.editor.show_prompt_line;

        // Propagate file-explorer settings to live runtime state (IgnorePatterns
        // and width are shadows of config, not read live on each render).
        self.active_window_mut().file_explorer_width = self.config.file_explorer.width;
        self.active_window_mut().file_explorer_side = self.config.file_explorer.side;
        self.quick_open_registry
            .set_file_ignore_patterns(&self.config.file_explorer.custom_ignore_patterns);
        let active_id = self.active_window.clone();
        if let Some(explorer) = self
            .windows
            .get_mut(&active_id)
            .and_then(|w| w.file_explorer.as_mut())
        {
            let root = explorer.tree().root_path().to_path_buf();
            let patterns = explorer.ignore_patterns_mut();
            patterns.set_show_hidden(self.config.file_explorer.show_hidden);
            patterns.set_show_gitignored(self.config.file_explorer.show_gitignored);
            patterns.set_respect_gitignore(self.config.file_explorer.respect_gitignore);
            patterns.set_custom_patterns(&root, &self.config.file_explorer.custom_ignore_patterns);
            explorer.set_compact_directories(self.config.file_explorer.compact_directories);
        }
        self.sync_quick_open_file_visibility();

        // On Windows, switch mouse tracking mode when mouse_hover_enabled changes.
        // Mode 1003 (all motion) is used for hover; mode 1002 (cell motion) otherwise.
        #[cfg(windows)]
        if old_mouse_hover != self.config.editor.mouse_hover_enabled {
            let mode = if self.config.editor.mouse_hover_enabled {
                fresh_winterm::MouseMode::AllMotion
            } else {
                // Clear any pending hover state when disabling
                self.active_window_mut().mouse_state.lsp_hover_state = None;
                self.active_window_mut().mouse_state.lsp_hover_request_sent = false;
                fresh_winterm::MouseMode::CellMotion
            };
            if let Err(e) = fresh_winterm::set_mouse_mode(mode) {
                tracing::error!("Failed to switch mouse mode: {}", e);
            }
        }

        self.refresh_open_buffer_settings_from_config();

        // Save ONLY the changes to disk (preserves external edits to the config file)
        let resolver =
            ConfigResolver::new(self.dir_context.clone(), self.working_dir().to_path_buf());

        let layer_name = match target_layer {
            ConfigLayer::User => "User",
            ConfigLayer::Project => "Project",
            ConfigLayer::Session => "Session",
            ConfigLayer::System => "System", // Should never happen
        };

        match resolver.save_changes_to_layer(&pending_changes, &pending_deletions, target_layer) {
            Ok(()) => {
                // Re-resolve from disk after saving so the live in-memory config
                // follows exactly the same normalization/merge path as restart
                // and manual reload. This matters for schema text fields whose
                // saved representation may be normalized before persistence.
                if let Ok(mut resolved_config) = resolver.resolve() {
                    // The files hold neither `setSetting` values nor plugin
                    // defaults; lay them back on (#3791).
                    let changed: Vec<String> = pending_changes
                        .keys()
                        .cloned()
                        .chain(pending_deletions.iter().cloned())
                        .collect();
                    self.reapply_session_config(&mut resolved_config, &changed);
                    self.set_config(resolved_config);
                    self.refresh_open_buffer_settings_from_config();
                    // Again, now the config is normalized: the earlier pass saw
                    // the raw tree, so a key the resolver rewrites (`wrap_column`'s
                    // zero sentinel) would leave views holding an unsaved value.
                    for window in self.windows.values_mut() {
                        window.resync_global_display_defaults();
                    }
                    self.invalidate_live_editor_layout_after_settings_save();
                }
                // Tell plugins the config moved under them. Fired once,
                // here, rather than from the earlier `set_config` above:
                // that one holds the pre-normalization tree, and a
                // handler reacting to a value the resolver is about to
                // rewrite would act on a state the user never saved.
                // Everything above this line only re-applies config to
                // *host* subsystems (theme, keybindings, LSP, bars,
                // explorer); plugins that expose settings — including
                // every `defineConfigX` field — have no other way to
                // learn a save happened.
                self.fire_config_changed_hook();
                self.set_status_message(
                    t!("settings.saved_to_layer", layer = layer_name).to_string(),
                );
                // Clear settings state entirely so next open creates fresh state
                // from the updated config. This fixes issue #474 where reopening
                // settings after save would show stale values.
                self.settings_state = None;
                // Settings can change single-cell glyphs used by the renderer.
                // Force a hardware redraw after closing the modal so any cells
                // previously painted with wider temporary/input text are cleared
                // immediately instead of lingering until a restart or resize.
                self.request_full_redraw();
            }
            Err(e) => {
                // A failed save means the change did not take effect (and the
                // config file was left untouched). Surface it loudly with a
                // modal popup, not just the easy-to-miss status bar.
                let err = e.to_string();
                self.set_status_message(
                    t!("settings.failed_to_save", error = err.clone()).to_string(),
                );
                self.show_settings_save_error_popup(target_layer, &err);
            }
        }
    }

    pub(super) fn refresh_open_buffer_settings_from_config(&mut self) {
        self.refresh_open_buffer_settings_for(None);
    }

    /// Re-resolve the settings of the open buffers in `language` (every open
    /// buffer for `None`) from the current config.
    pub(super) fn refresh_open_buffer_settings_for(&mut self, language: Option<&str>) {
        let config = self.config.clone();
        for window in self.windows.values_mut() {
            for state in window.buffers.as_map_mut().values_mut() {
                if language.is_none_or(|language| state.language == language) {
                    state.apply_buffer_config(&config);
                }
            }
        }
    }

    pub(super) fn invalidate_live_editor_layout_after_settings_save(&mut self) {
        for window in self.windows.values_mut() {
            for state in window.buffers.as_map_mut().values_mut() {
                state.wrap_indices.clear();
            }

            if let Some((_, view_states)) = window.buffers.splits_mut() {
                for view_state in view_states.values_mut() {
                    for (_, buffer_view_state) in view_state.buffer_states_mut() {
                        buffer_view_state.viewport.wrap_row_cache.clear();
                    }
                }
            }

            window.clear_pane_rows();
        }
    }

    /// Open the config file for the specified layer in the editor.
    /// Creates the file with default template if it doesn't exist.
    /// If there are pending changes in the Settings UI, warns the user and doesn't proceed.
    pub fn open_config_file(&mut self, layer: ConfigLayer) -> AnyhowResult<()> {
        // Check for pending changes before opening config file
        if let Some(ref state) = self.settings_state {
            if state.has_changes() {
                self.set_status_message(t!("settings.pending_changes").to_string());
                return Ok(());
            }
        }

        let resolver =
            ConfigResolver::new(self.dir_context.clone(), self.working_dir().to_path_buf());

        let path = match layer {
            ConfigLayer::User => resolver.user_config_path(),
            ConfigLayer::Project => resolver.project_config_write_path(),
            ConfigLayer::Session => resolver.session_config_path(),
            ConfigLayer::System => {
                self.set_status_message(t!("settings.cannot_edit_system").to_string());
                return Ok(());
            }
        };

        // Create parent directory if needed
        if let Some(parent) = path.parent() {
            self.authority()
                .filesystem
                .create_dir_all(parent.as_host())?;
        }

        // Create file with template if it doesn't exist
        if !self.authority().filesystem.exists(path.as_host()) {
            let template = match layer {
                ConfigLayer::User => {
                    r#"{
  "version": 1,
  "theme": "default",
  "editor": {
    "tab_size": 4,
    "line_numbers": true
  }
}
"#
                }
                ConfigLayer::Project => {
                    r#"{
  "version": 1,
  "editor": {
    "tab_size": 4
  },
  "languages": {}
}
"#
                }
                ConfigLayer::Session => {
                    r#"{
  "version": 1
}
"#
                }
                ConfigLayer::System => unreachable!(),
            };
            self.authority()
                .filesystem
                .write_file(path.as_host(), template.as_bytes())?;
        }

        // Close settings and open the config file
        self.settings_state = None;
        match self.open_file(&path) {
            Ok(_) => {
                let layer_name = match layer {
                    ConfigLayer::User => "User",
                    ConfigLayer::Project => "Project",
                    ConfigLayer::Session => "Session",
                    ConfigLayer::System => "System",
                };
                self.set_status_message(
                    t!(
                        "settings.editing_config",
                        layer = layer_name,
                        path = path.display().to_string()
                    )
                    .to_string(),
                );
            }
            Err(e) => {
                // Check if this is a large file encoding confirmation error
                if let Some(confirmation) =
                    e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                {
                    self.start_large_file_encoding_confirmation(confirmation);
                } else {
                    self.set_status_message(
                        t!("file.error_opening", error = e.to_string()).to_string(),
                    );
                }
            }
        }

        Ok(())
    }

    /// Activate/toggle the currently selected setting
    pub fn settings_activate_current(&mut self) {
        use crate::view::settings::FocusPanel;

        // Check if we're in the Footer panel - handle button activation
        let focus_panel = self
            .settings_state
            .as_ref()
            .map(|s| s.focus_panel())
            .unwrap_or(FocusPanel::Categories);

        if focus_panel == FocusPanel::Footer {
            use crate::view::shell::settings::Button;
            let Some(button) = self
                .settings_state
                .as_ref()
                .map(|s| Button::from_index(s.footer_button_index))
            else {
                return;
            };
            match button {
                Button::Layer => {
                    if let Some(ref mut state) = self.settings_state {
                        state.cycle_target_layer();
                    }
                }
                Button::Save => self.close_settings(true),
                Button::Cancel => self.close_settings(false),
                Button::Edit => {
                    if let Some(layer) = self.settings_state.as_ref().map(|s| s.target_layer) {
                        // Best-effort: the file may not exist yet.
                        #[allow(clippy::let_underscore_must_use)]
                        let _ = self.open_config_file(layer);
                    }
                }
            }
            return;
        }

        // When Categories panel is focused, Enter does nothing to settings controls
        // (keys should not leak to the right panel)
        if focus_panel == FocusPanel::Categories {
            return;
        }

        // The control's kind acts: a toggle flips, a number opens its
        // draft, a dropdown its list (or, open, commits and closes it), a
        // text field or a JSON editor its editor, a dual list takes the
        // keyboard (or, live, moves the item under its cursor across), a
        // map's or an object array's list opens its cursor's row, a text
        // list opens its add row (or makes its draft an item).
        if let Some(ref mut state) = self.settings_state {
            state.activate_current();
        }
    }

    /// Increment the current setting value (for Number and Dropdown controls)
    pub fn settings_increment_current(&mut self) {
        use crate::view::settings::FocusPanel;

        // Check if we're in the Footer panel - navigate buttons instead
        let focus_panel = self
            .settings_state
            .as_ref()
            .map(|s| s.focus_panel())
            .unwrap_or(FocusPanel::Categories);

        if focus_panel == FocusPanel::Footer {
            if let Some(ref mut state) = self.settings_state {
                // Navigate to next footer button (wrapping around)
                state.footer_button_index =
                    (state.footer_button_index + 1) % crate::view::shell::settings::Button::COUNT;
            }
            return;
        }

        // When Categories panel is focused, Left/Right don't affect settings controls
        if focus_panel == FocusPanel::Categories {
            return;
        }

        // Number inc/dec removed — direct typing only. Action still
        // exists for Dropdown cycling.
        if let Some(ref mut state) = self.settings_state {
            state.cycle_dropdown(1);
        }
    }

    /// Decrement the current setting value (for Number and Dropdown controls)
    pub fn settings_decrement_current(&mut self) {
        use crate::view::settings::FocusPanel;

        // Check if we're in the Footer panel - navigate buttons instead
        let focus_panel = self
            .settings_state
            .as_ref()
            .map(|s| s.focus_panel())
            .unwrap_or(FocusPanel::Categories);

        if focus_panel == FocusPanel::Footer {
            if let Some(ref mut state) = self.settings_state {
                // Navigate to previous footer button (wrapping around)
                state.footer_button_index = if state.footer_button_index == 0 {
                    crate::view::shell::settings::Button::COUNT - 1
                } else {
                    state.footer_button_index - 1
                };
            }
            return;
        }

        // When Categories panel is focused, Left/Right don't affect settings controls
        if focus_panel == FocusPanel::Categories {
            return;
        }

        // Number inc/dec removed — direct typing only. Action still
        // exists for Dropdown cycling.
        if let Some(ref mut state) = self.settings_state {
            state.cycle_dropdown(-1);
        }
    }

    /// Apply plugin configuration changes by loading/unloading plugins as needed
    fn apply_plugin_config_changes(
        &mut self,
        old_plugins: &std::collections::HashMap<String, crate::config::PluginConfig>,
    ) {
        // Collect changes first to avoid borrow issues
        let changes: Vec<_> = self
            .config
            .plugins
            .iter()
            .filter_map(|(name, new_config)| {
                let was_enabled = old_plugins.get(name).map(|c| c.enabled).unwrap_or(true);
                if new_config.enabled != was_enabled {
                    Some((name.clone(), new_config.enabled, new_config.path.clone()))
                } else {
                    None
                }
            })
            .collect();

        // Apply changes
        for (name, now_enabled, path) in changes {
            if now_enabled {
                // Plugin was disabled, now enabled - load it
                if let Some(ref path) = path {
                    tracing::info!("Loading newly enabled plugin: {}", name);
                    let package_dir = crate::services::plugins::dirs::package_dir_of_entry(
                        &self.dir_context.config_dir,
                        path,
                    );
                    let load_result = self
                        .plugin_manager
                        .read()
                        .unwrap()
                        .load_plugin(path, package_dir.as_deref());
                    if let Err(e) = load_result {
                        tracing::error!("Failed to load plugin '{}': {}", name, e);
                        self.set_status_message(format!("Failed to load plugin '{}': {}", name, e));
                    }
                }
            } else {
                // Plugin was enabled, now disabled - unload it
                tracing::info!("Unloading disabled plugin: {}", name);
                let unload_result = self.plugin_manager.write().unwrap().unload_plugin(&name);
                if let Err(e) = unload_result {
                    tracing::error!("Failed to unload plugin '{}': {}", name, e);
                    self.set_status_message(format!("Failed to unload plugin '{}': {}", name, e));
                } else {
                    // Clean up status bar tokens for this plugin
                    self.remove_plugin_status_bar_elements(&name);
                }
            }
        }
    }
}
