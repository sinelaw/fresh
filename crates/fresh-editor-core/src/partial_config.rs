//! Partial configuration types for layered config merging.
//!
//! This module provides `Option`-wrapped versions of all config structs,
//! enabling a 4-level overlay architecture (System → User → Project → Session).

use crate::config::{
    ClipboardConfig, CursorStyle, FileBrowserConfig, FileExplorerConfig, FormatterConfig,
    IndentationGuideMode, Keybinding, KeybindingMapName, KeymapConfig, LanguageConfig,
    LineEndingOption, OnSaveAction, PluginConfig, TerminalConfig, ThemeName, WarningsConfig,
};
use crate::types::LspLanguageConfig;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};

/// Trait for merging configuration layers.
/// Higher precedence values (self) override lower precedence (other).
pub trait Merge {
    /// Merge values from a lower-precedence layer into this layer.
    /// Values already set in self take precedence over values in other.
    fn merge_from(&mut self, other: &Self);
}

impl<T: Clone> Merge for Option<T> {
    fn merge_from(&mut self, other: &Self) {
        if self.is_none() {
            *self = other.clone();
        }
    }
}

/// Merge two HashMaps where self's entries take precedence.
/// Entries from other are added if not present in self.
fn merge_hashmap<K: Clone + Eq + std::hash::Hash, V: Clone>(
    target: &mut Option<HashMap<K, V>>,
    other: &Option<HashMap<K, V>>,
) {
    match (target, other) {
        (Some(t), Some(o)) => {
            for (key, value) in o {
                t.entry(key.clone()).or_insert_with(|| value.clone());
            }
        }
        (t @ None, Some(o)) => {
            *t = Some(o.clone());
        }
        _ => {}
    }
}

/// Merge two HashMaps where values implement Merge (for recursive merging).
fn merge_hashmap_recursive<K, V>(target: &mut Option<HashMap<K, V>>, other: &Option<HashMap<K, V>>)
where
    K: Clone + Eq + std::hash::Hash,
    V: Clone + Merge + Default,
{
    match (target, other) {
        (Some(t), Some(o)) => {
            for (key, value) in o {
                t.entry(key.clone())
                    .and_modify(|existing| existing.merge_from(value))
                    .or_insert_with(|| value.clone());
            }
        }
        (t @ None, Some(o)) => {
            *t = Some(o.clone());
        }
        _ => {}
    }
}

/// Partial configuration where all fields are optional.
/// Represents a single configuration layer (User, Project, or Session).
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialConfig {
    pub version: Option<u32>,
    pub theme: Option<ThemeName>,
    pub locale: Option<String>,
    pub check_for_updates: Option<bool>,
    pub self_update: Option<bool>,
    pub auto_attach: Option<bool>,
    pub open_last_workspace: Option<bool>,
    pub editor: Option<PartialEditorConfig>,
    pub file_explorer: Option<PartialFileExplorerConfig>,
    pub file_browser: Option<PartialFileBrowserConfig>,
    pub clipboard: Option<PartialClipboardConfig>,
    pub sidebar: Option<PartialSidebarConfig>,
    pub terminal: Option<PartialTerminalConfig>,
    pub keybindings: Option<Vec<Keybinding>>,
    pub keybinding_maps: Option<HashMap<String, KeymapConfig>>,
    pub active_keybinding_map: Option<KeybindingMapName>,
    pub languages: Option<HashMap<String, PartialLanguageConfig>>,
    pub default_language: Option<String>,
    pub lsp_enabled: Option<bool>,
    pub lsp: Option<HashMap<String, LspLanguageConfig>>,
    pub diagnostic_classes: Option<HashMap<String, Vec<crate::types::DiagnosticClass>>>,
    pub code_action_menus: Option<HashMap<String, crate::types::CodeActionMenu>>,
    pub universal_lsp: Option<HashMap<String, LspLanguageConfig>>,
    pub warnings: Option<PartialWarningsConfig>,
    pub plugins: Option<HashMap<String, PartialPluginConfig>>,
    pub packages: Option<PartialPackagesConfig>,
    /// Environment detectors — overridden wholesale (the whole detector list
    /// is replaced if provided), not merged per-detector.
    pub env: Option<crate::config::EnvConfig>,
    pub web: Option<PartialWebConfig>,
    pub workspace_trust: Option<PartialWorkspaceTrustConfig>,
    /// `lsp` keys whose lone server entry leaves out `auto_start` (filled by
    /// [`PartialConfig::from_layer_value`]; not part of the file format).
    /// Such an entry inherits `auto_start` from a lower layer's entry when
    /// layers merge, else from the built-in server on resolve.
    #[serde(skip)]
    pub lsp_auto_start_unset: HashSet<String>,
    /// Same as `lsp_auto_start_unset`, for `universal_lsp`.
    #[serde(skip)]
    pub universal_lsp_auto_start_unset: HashSet<String>,
}

impl PartialConfig {
    /// Take out every setting that chooses what program runs, or gives a key
    /// an action that can run one (or grant trust): what a repository may not
    /// set before the user trusts it. Returns the JSON
    /// pointers of those it had.
    ///
    /// Every field is named here, and those of `terminal` and `languages`, so
    /// that a new one doesn't compile until someone has said which kind it is.
    /// `editor`'s are not: one that names a program must be added by hand.
    pub(crate) fn take_what_runs(&mut self) -> Vec<String> {
        let Self {
            // Choose what runs.
            terminal,
            keybindings,
            keybinding_maps,
            active_keybinding_map,
            editor,
            languages,
            lsp,
            universal_lsp,
            lsp_auto_start_unset,
            universal_lsp_auto_start_unset,
            plugins,
            packages,
            env,
            // Don't.
            version: _,
            theme: _,
            locale: _,
            check_for_updates: _,
            self_update: _,
            auto_attach: _,
            open_last_workspace: _,
            file_explorer: _,
            file_browser: _,
            clipboard: _,
            sidebar: _,
            default_language: _,
            lsp_enabled: _,
            diagnostic_classes: _,
            code_action_menus: _,
            warnings: _,
            web: _,
            workspace_trust: _,
        } = self;
        fn take<T>(taken: &mut Vec<String>, name: impl Into<String>, setting: &mut Option<T>) {
            if setting.take().is_some() {
                taken.push(name.into());
            }
        }
        lsp_auto_start_unset.clear();
        universal_lsp_auto_start_unset.clear();
        let mut taken = Vec::new();
        take(&mut taken, "/lsp", lsp);
        take(&mut taken, "/universal_lsp", universal_lsp);
        // Any setting of a plugin's can name a program: only the plugin knows.
        take(&mut taken, "/plugins", plugins);
        take(&mut taken, "/packages", packages);
        take(&mut taken, "/env", env);
        take(&mut taken, "/keybindings", keybindings);
        take(&mut taken, "/keybinding_maps", keybinding_maps);
        take(&mut taken, "/active_keybinding_map", active_keybinding_map);
        // The rest of `editor` is how text looks and is edited.
        if let Some(editor) = editor {
            take(
                &mut taken,
                "/editor/external_image_programs",
                &mut editor.external_image_programs,
            );
        }
        if let Some(PartialTerminalConfig {
            shell,
            resume_programs,
            resume_programs_as_root,
            jump_to_end_on_output: _,
            skip_app_execution_alias: _,
            // Only the agents Fresh knows, which the user ran there before.
            resume_agents: _,
            mouse_drag_selects: _,
            mouse_forwarding: _,
            kitty_graphics: _,
            advertise_image_support: _,
            graphics: _,
            close_on_exit: _,
            pass_ctrl_v_without_text: _,
            clipboard_write,
        }) = terminal
        {
            take(&mut taken, "/terminal/shell", shell);
            take(&mut taken, "/terminal/resume_programs", resume_programs);
            take(
                &mut taken,
                "/terminal/resume_programs_as_root",
                resume_programs_as_root,
            );
            // Runs nothing, but lets what runs write the user's clipboard.
            take(&mut taken, "/terminal/clipboard_write", clipboard_write);
        }
        for (
            language,
            PartialLanguageConfig {
                formatter,
                format_on_save,
                on_save,
                extensions: _,
                filenames: _,
                grammar: _,
                comment_prefix: _,
                block_comment_start: _,
                block_comment_end: _,
                auto_indent: _,
                auto_close: _,
                auto_surround: _,
                textmate_grammar: _,
                show_whitespace_tabs: _,
                line_wrap: _,
                wrap_column: _,
                page_view: _,
                page_width: _,
                use_tabs: _,
                tab_size: _,
                word_characters: _,
                indent: _,
                indentation_guide: _,
                // Text edits, no programs.
                edit_rules: _,
            },
        ) in languages.iter_mut().flatten()
        {
            let language = language.replace('~', "~0").replace('/', "~1");
            let name = |field: &str| format!("/languages/{language}/{field}");
            take(&mut taken, name("formatter"), formatter);
            take(&mut taken, name("format_on_save"), format_on_save);
            take(&mut taken, name("on_save"), on_save);
        }
        taken
    }
}

impl Merge for PartialConfig {
    fn merge_from(&mut self, other: &Self) {
        self.version.merge_from(&other.version);
        self.theme.merge_from(&other.theme);
        self.locale.merge_from(&other.locale);
        self.check_for_updates.merge_from(&other.check_for_updates);
        self.self_update.merge_from(&other.self_update);
        self.auto_attach.merge_from(&other.auto_attach);
        self.open_last_workspace
            .merge_from(&other.open_last_workspace);

        // Nested structs: merge recursively
        merge_partial(&mut self.editor, &other.editor);
        merge_partial(&mut self.file_explorer, &other.file_explorer);
        merge_partial(&mut self.file_browser, &other.file_browser);
        merge_partial(&mut self.clipboard, &other.clipboard);
        merge_partial(&mut self.sidebar, &other.sidebar);
        merge_partial(&mut self.terminal, &other.terminal);
        merge_partial(&mut self.warnings, &other.warnings);
        merge_partial(&mut self.packages, &other.packages);
        merge_partial(&mut self.web, &other.web);
        merge_partial(&mut self.workspace_trust, &other.workspace_trust);
        // Env detectors: higher precedence replaces the whole list.
        self.env.merge_from(&other.env);

        // Lists: higher precedence replaces (per design doc)
        self.keybindings.merge_from(&other.keybindings);

        // HashMaps: merge entries, higher precedence wins on key collision
        merge_hashmap(&mut self.keybinding_maps, &other.keybinding_maps);
        merge_hashmap_recursive(&mut self.languages, &other.languages);
        self.default_language.merge_from(&other.default_language);
        self.lsp_enabled.merge_from(&other.lsp_enabled);
        merge_hashmap(&mut self.diagnostic_classes, &other.diagnostic_classes);
        merge_hashmap(&mut self.code_action_menus, &other.code_action_menus);
        merge_lsp_map(
            &mut self.lsp,
            &mut self.lsp_auto_start_unset,
            &other.lsp,
            &other.lsp_auto_start_unset,
        );
        merge_lsp_map(
            &mut self.universal_lsp,
            &mut self.universal_lsp_auto_start_unset,
            &other.universal_lsp,
            &other.universal_lsp_auto_start_unset,
        );
        merge_hashmap_recursive(&mut self.plugins, &other.plugins);

        self.active_keybinding_map
            .merge_from(&other.active_keybinding_map);
    }
}

/// Merge an `lsp` / `universal_lsp` map from a lower layer. Entries merge
/// whole (the higher layer's entry wins), except that a lone server whose
/// entry leaves out `auto_start` (listed in `target_unset`) takes it from the
/// lower layer's lone server for the same key, when that one sets it.
fn merge_lsp_map(
    target: &mut Option<HashMap<String, LspLanguageConfig>>,
    target_unset: &mut HashSet<String>,
    other: &Option<HashMap<String, LspLanguageConfig>>,
    other_unset: &HashSet<String>,
) {
    let Some(other_map) = other else {
        return;
    };
    if let Some(target_map) = target.as_mut() {
        target_unset.retain(|key| {
            let (Some(higher), Some(lower)) = (target_map.get_mut(key), other_map.get(key)) else {
                return true;
            };
            if other_unset.contains(key) {
                return true;
            }
            match (higher.as_mut_slice(), lower.as_slice()) {
                ([higher], [lower]) => {
                    higher.auto_start = lower.auto_start;
                    false
                }
                _ => true,
            }
        });
    }
    for key in other_unset {
        if !target.as_ref().is_some_and(|t| t.contains_key(key)) {
            target_unset.insert(key.clone());
        }
    }
    merge_hashmap(target, other);
}

/// A user server entry that leaves out `auto_start` (`unset`) and only
/// tweaks the built-in server (no `command`, or the same one) takes the
/// built-in's `auto_start`; a server the user defines keeps the default.
fn inherit_builtin_auto_start(
    user: &mut crate::types::LspServerConfig,
    builtin: &crate::types::LspServerConfig,
    unset: bool,
) {
    if unset && (user.command.is_empty() || user.command == builtin.command) {
        user.auto_start = builtin.auto_start;
    }
}

/// Helper to merge nested partial structs.
fn merge_partial<T: Merge + Clone>(target: &mut Option<T>, other: &Option<T>) {
    match (target, other) {
        (Some(t), Some(o)) => t.merge_from(o),
        (t @ None, Some(o)) => *t = Some(o.clone()),
        _ => {}
    }
}

/// Partial editor configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialEditorConfig {
    pub use_tabs: Option<bool>,
    pub tab_size: Option<usize>,
    pub auto_indent: Option<bool>,
    pub auto_close: Option<bool>,
    pub auto_surround: Option<bool>,
    pub virtual_space: Option<crate::config::VirtualSpaceMode>,
    pub animations: Option<bool>,
    pub cursor_jump_animation: Option<bool>,
    pub viewport_edge_fade: Option<bool>,
    pub line_numbers: Option<bool>,
    pub relative_line_numbers: Option<bool>,
    pub scroll_offset: Option<usize>,
    pub syntax_highlighting: Option<bool>,
    pub highlight_current_line: Option<bool>,
    pub highlight_occurrences: Option<bool>,
    pub hide_current_line_on_selection: Option<bool>,
    pub highlight_current_column: Option<bool>,
    pub line_wrap: Option<bool>,
    pub wrap_indent: Option<bool>,
    pub wrap_column: Option<Option<usize>>,
    pub page_width: Option<Option<usize>>,
    pub snapshot_interval: Option<usize>,
    pub large_file_threshold_bytes: Option<u64>,
    pub estimated_line_length: Option<usize>,
    pub enable_inlay_hints: Option<bool>,
    pub enable_semantic_tokens_full: Option<bool>,
    pub diagnostics_inline_text: Option<bool>,
    pub recovery_enabled: Option<bool>,
    pub auto_recovery_save_interval_secs: Option<u32>,
    pub auto_save_enabled: Option<bool>,
    pub auto_save_interval_secs: Option<u32>,
    pub hot_exit: Option<bool>,
    pub confirm_quit: Option<bool>,
    pub restore_previous_session: Option<bool>,
    pub skip_session_restore_when_files_passed: Option<bool>,
    pub resume_in_terminal: Option<bool>,
    pub ephemeral_file_patterns: Option<Vec<String>>,
    pub auto_create_empty_buffer_on_last_buffer_close: Option<bool>,
    pub highlight_context_bytes: Option<usize>,
    pub mouse_wheel_scroll_lines: Option<usize>,
    pub smooth_scroll: Option<bool>,
    pub mouse_hover_enabled: Option<bool>,
    pub mouse_hover_delay_ms: Option<u64>,
    pub double_click_time_ms: Option<u64>,
    pub auto_revert_poll_interval_ms: Option<u64>,
    pub read_concurrency: Option<usize>,
    pub file_tree_poll_interval_ms: Option<u64>,
    pub default_line_ending: Option<LineEndingOption>,
    pub trim_trailing_whitespace_on_save: Option<bool>,
    pub ensure_final_newline_on_save: Option<bool>,
    pub auto_read_only: Option<bool>,
    pub highlight_matching_brackets: Option<bool>,
    pub rainbow_brackets: Option<bool>,
    pub cursor_style: Option<CursorStyle>,
    pub bidi_reordering: Option<crate::config::BidiReordering>,
    pub keyboard_disambiguate_escape_codes: Option<bool>,
    pub keyboard_report_event_types: Option<bool>,
    pub keyboard_report_alternate_keys: Option<bool>,
    pub keyboard_report_all_keys_as_escape_codes: Option<bool>,
    pub completion_popup_auto_show: Option<bool>,
    pub quick_suggestions: Option<bool>,
    pub quick_suggestions_delay_ms: Option<u64>,
    pub suggest_on_trigger_characters: Option<bool>,
    pub show_menu_bar: Option<bool>,
    pub screensaver_enabled: Option<bool>,
    pub screensaver_idle_minutes: Option<u32>,
    pub menu_bar_mnemonics: Option<bool>,
    pub show_tab_bar: Option<bool>,
    pub auto_hide_tab_bar: Option<bool>,
    pub show_status_bar: Option<bool>,
    pub status_bar: Option<crate::config::StatusBarConfig>,
    pub search: Option<PartialSearchConfig>,
    pub show_prompt_line: Option<bool>,
    pub show_vertical_scrollbar: Option<bool>,
    pub show_horizontal_scrollbar: Option<bool>,
    pub show_tilde: Option<bool>,
    pub nerd_font_icons: Option<bool>,
    pub use_terminal_bg: Option<bool>,
    pub set_window_title: Option<bool>,
    pub terminal_auto_title: Option<bool>,
    pub rulers: Option<Vec<usize>>,
    pub indentation_guide: Option<IndentationGuideMode>,
    pub indentation_guide_glyph: Option<String>,
    pub rainbow_indentation: Option<bool>,
    pub external_image_programs: Option<bool>,
    pub whitespace_show: Option<bool>,
    pub whitespace_spaces_leading: Option<bool>,
    pub whitespace_spaces_inner: Option<bool>,
    pub whitespace_spaces_trailing: Option<bool>,
    pub whitespace_tabs_leading: Option<bool>,
    pub whitespace_tabs_inner: Option<bool>,
    pub whitespace_tabs_trailing: Option<bool>,
    pub whitespace_newlines: Option<bool>,
    pub whitespace_carriage_returns: Option<bool>,
    pub whitespace_in_selection: Option<bool>,
}

impl Merge for PartialEditorConfig {
    fn merge_from(&mut self, other: &Self) {
        self.highlight_current_line
            .merge_from(&other.highlight_current_line);
        self.highlight_occurrences
            .merge_from(&other.highlight_occurrences);
        self.hide_current_line_on_selection
            .merge_from(&other.hide_current_line_on_selection);
        self.highlight_current_column
            .merge_from(&other.highlight_current_column);
        self.use_tabs.merge_from(&other.use_tabs);
        self.tab_size.merge_from(&other.tab_size);
        self.auto_indent.merge_from(&other.auto_indent);
        self.auto_close.merge_from(&other.auto_close);
        self.auto_surround.merge_from(&other.auto_surround);
        self.virtual_space.merge_from(&other.virtual_space);
        self.animations.merge_from(&other.animations);
        self.cursor_jump_animation
            .merge_from(&other.cursor_jump_animation);
        self.viewport_edge_fade
            .merge_from(&other.viewport_edge_fade);
        self.line_numbers.merge_from(&other.line_numbers);
        self.relative_line_numbers
            .merge_from(&other.relative_line_numbers);
        self.scroll_offset.merge_from(&other.scroll_offset);
        self.syntax_highlighting
            .merge_from(&other.syntax_highlighting);
        self.line_wrap.merge_from(&other.line_wrap);
        self.wrap_indent.merge_from(&other.wrap_indent);
        self.wrap_column.merge_from(&other.wrap_column);
        self.page_width.merge_from(&other.page_width);
        self.snapshot_interval.merge_from(&other.snapshot_interval);
        self.large_file_threshold_bytes
            .merge_from(&other.large_file_threshold_bytes);
        self.estimated_line_length
            .merge_from(&other.estimated_line_length);
        self.enable_inlay_hints
            .merge_from(&other.enable_inlay_hints);
        self.enable_semantic_tokens_full
            .merge_from(&other.enable_semantic_tokens_full);
        self.diagnostics_inline_text
            .merge_from(&other.diagnostics_inline_text);
        self.recovery_enabled.merge_from(&other.recovery_enabled);
        self.auto_recovery_save_interval_secs
            .merge_from(&other.auto_recovery_save_interval_secs);
        self.auto_save_enabled.merge_from(&other.auto_save_enabled);
        self.auto_save_interval_secs
            .merge_from(&other.auto_save_interval_secs);
        self.hot_exit.merge_from(&other.hot_exit);
        self.confirm_quit.merge_from(&other.confirm_quit);
        self.restore_previous_session
            .merge_from(&other.restore_previous_session);
        self.skip_session_restore_when_files_passed
            .merge_from(&other.skip_session_restore_when_files_passed);
        self.resume_in_terminal
            .merge_from(&other.resume_in_terminal);
        self.ephemeral_file_patterns
            .merge_from(&other.ephemeral_file_patterns);
        self.auto_create_empty_buffer_on_last_buffer_close
            .merge_from(&other.auto_create_empty_buffer_on_last_buffer_close);
        self.highlight_context_bytes
            .merge_from(&other.highlight_context_bytes);
        self.mouse_wheel_scroll_lines
            .merge_from(&other.mouse_wheel_scroll_lines);
        self.smooth_scroll.merge_from(&other.smooth_scroll);
        self.mouse_hover_enabled
            .merge_from(&other.mouse_hover_enabled);
        self.mouse_hover_delay_ms
            .merge_from(&other.mouse_hover_delay_ms);
        self.double_click_time_ms
            .merge_from(&other.double_click_time_ms);
        self.auto_revert_poll_interval_ms
            .merge_from(&other.auto_revert_poll_interval_ms);
        self.read_concurrency.merge_from(&other.read_concurrency);
        self.file_tree_poll_interval_ms
            .merge_from(&other.file_tree_poll_interval_ms);
        self.default_line_ending
            .merge_from(&other.default_line_ending);
        self.trim_trailing_whitespace_on_save
            .merge_from(&other.trim_trailing_whitespace_on_save);
        self.ensure_final_newline_on_save
            .merge_from(&other.ensure_final_newline_on_save);
        self.auto_read_only.merge_from(&other.auto_read_only);
        self.highlight_matching_brackets
            .merge_from(&other.highlight_matching_brackets);
        self.rainbow_brackets.merge_from(&other.rainbow_brackets);
        self.cursor_style.merge_from(&other.cursor_style);
        self.bidi_reordering.merge_from(&other.bidi_reordering);
        self.keyboard_disambiguate_escape_codes
            .merge_from(&other.keyboard_disambiguate_escape_codes);
        self.keyboard_report_event_types
            .merge_from(&other.keyboard_report_event_types);
        self.keyboard_report_alternate_keys
            .merge_from(&other.keyboard_report_alternate_keys);
        self.keyboard_report_all_keys_as_escape_codes
            .merge_from(&other.keyboard_report_all_keys_as_escape_codes);
        self.completion_popup_auto_show
            .merge_from(&other.completion_popup_auto_show);
        self.quick_suggestions.merge_from(&other.quick_suggestions);
        self.quick_suggestions_delay_ms
            .merge_from(&other.quick_suggestions_delay_ms);
        self.suggest_on_trigger_characters
            .merge_from(&other.suggest_on_trigger_characters);
        self.show_menu_bar.merge_from(&other.show_menu_bar);
        self.screensaver_enabled
            .merge_from(&other.screensaver_enabled);
        self.screensaver_idle_minutes
            .merge_from(&other.screensaver_idle_minutes);
        self.menu_bar_mnemonics
            .merge_from(&other.menu_bar_mnemonics);
        self.show_tab_bar.merge_from(&other.show_tab_bar);
        self.auto_hide_tab_bar.merge_from(&other.auto_hide_tab_bar);
        self.show_status_bar.merge_from(&other.show_status_bar);
        if other.status_bar.is_some() {
            self.status_bar = other.status_bar.clone();
        }
        merge_partial(&mut self.search, &other.search);
        self.show_prompt_line.merge_from(&other.show_prompt_line);
        self.show_vertical_scrollbar
            .merge_from(&other.show_vertical_scrollbar);
        self.show_horizontal_scrollbar
            .merge_from(&other.show_horizontal_scrollbar);
        self.show_tilde.merge_from(&other.show_tilde);
        self.nerd_font_icons.merge_from(&other.nerd_font_icons);
        self.use_terminal_bg.merge_from(&other.use_terminal_bg);
        self.set_window_title.merge_from(&other.set_window_title);
        self.terminal_auto_title
            .merge_from(&other.terminal_auto_title);
        self.rulers.merge_from(&other.rulers);
        self.indentation_guide.merge_from(&other.indentation_guide);
        self.indentation_guide_glyph
            .merge_from(&other.indentation_guide_glyph);
        self.rainbow_indentation
            .merge_from(&other.rainbow_indentation);
        self.external_image_programs
            .merge_from(&other.external_image_programs);
        self.whitespace_show.merge_from(&other.whitespace_show);
        self.whitespace_spaces_leading
            .merge_from(&other.whitespace_spaces_leading);
        self.whitespace_spaces_inner
            .merge_from(&other.whitespace_spaces_inner);
        self.whitespace_spaces_trailing
            .merge_from(&other.whitespace_spaces_trailing);
        self.whitespace_tabs_leading
            .merge_from(&other.whitespace_tabs_leading);
        self.whitespace_tabs_inner
            .merge_from(&other.whitespace_tabs_inner);
        self.whitespace_tabs_trailing
            .merge_from(&other.whitespace_tabs_trailing);
        self.whitespace_newlines
            .merge_from(&other.whitespace_newlines);
        self.whitespace_carriage_returns
            .merge_from(&other.whitespace_carriage_returns);
        self.whitespace_in_selection
            .merge_from(&other.whitespace_in_selection);
    }
}

/// Partial file explorer configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialFileExplorerConfig {
    pub respect_gitignore: Option<bool>,
    pub show_hidden: Option<bool>,
    pub show_gitignored: Option<bool>,
    pub custom_ignore_patterns: Option<Vec<String>>,
    #[serde(
        default,
        deserialize_with = "crate::config::explorer_width::deserialize_optional"
    )]
    pub width: Option<crate::config::ExplorerWidth>,
    pub preview_tabs: Option<bool>,
    pub side: Option<crate::config::FileExplorerSide>,
    pub follow_active_buffer: Option<bool>,
    pub auto_open_on_last_buffer_close: Option<bool>,
    pub compact_directories: Option<bool>,
    pub tree_indicator_collapsed: Option<String>,
    pub tree_indicator_expanded: Option<String>,
}

impl Merge for PartialFileExplorerConfig {
    fn merge_from(&mut self, other: &Self) {
        self.respect_gitignore.merge_from(&other.respect_gitignore);
        self.show_hidden.merge_from(&other.show_hidden);
        self.show_gitignored.merge_from(&other.show_gitignored);
        self.custom_ignore_patterns
            .merge_from(&other.custom_ignore_patterns);
        self.width.merge_from(&other.width);
        self.preview_tabs.merge_from(&other.preview_tabs);
        self.side.merge_from(&other.side);
        self.follow_active_buffer
            .merge_from(&other.follow_active_buffer);
        self.auto_open_on_last_buffer_close
            .merge_from(&other.auto_open_on_last_buffer_close);
        self.compact_directories
            .merge_from(&other.compact_directories);
        self.tree_indicator_collapsed
            .merge_from(&other.tree_indicator_collapsed);
        self.tree_indicator_expanded
            .merge_from(&other.tree_indicator_expanded);
    }
}

/// Partial file browser configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialFileBrowserConfig {
    pub show_hidden: Option<bool>,
}

impl Merge for PartialFileBrowserConfig {
    fn merge_from(&mut self, other: &Self) {
        self.show_hidden.merge_from(&other.show_hidden);
    }
}

/// Partial clipboard configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialClipboardConfig {
    pub use_osc52: Option<bool>,
    pub use_system_clipboard: Option<bool>,
}

impl Merge for PartialClipboardConfig {
    fn merge_from(&mut self, other: &Self) {
        self.use_osc52.merge_from(&other.use_osc52);
        self.use_system_clipboard
            .merge_from(&other.use_system_clipboard);
    }
}

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialSidebarConfig {
    pub accordion: Option<crate::config::SidebarAccordion>,
}

impl Merge for PartialSidebarConfig {
    fn merge_from(&mut self, other: &Self) {
        self.accordion.merge_from(&other.accordion);
    }
}

impl From<&crate::config::SidebarConfig> for PartialSidebarConfig {
    fn from(cfg: &crate::config::SidebarConfig) -> Self {
        Self {
            accordion: Some(cfg.accordion),
        }
    }
}

impl PartialSidebarConfig {
    pub fn resolve(self, defaults: &crate::config::SidebarConfig) -> crate::config::SidebarConfig {
        crate::config::SidebarConfig {
            accordion: self.accordion.unwrap_or(defaults.accordion),
        }
    }
}

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialWebConfig {
    pub skin: Option<String>,
}

impl Merge for PartialWebConfig {
    fn merge_from(&mut self, other: &Self) {
        self.skin.merge_from(&other.skin);
    }
}

impl From<&crate::config::WebConfig> for PartialWebConfig {
    fn from(cfg: &crate::config::WebConfig) -> Self {
        Self {
            skin: cfg.skin.clone(),
        }
    }
}

impl PartialWebConfig {
    pub fn resolve(self, defaults: &crate::config::WebConfig) -> crate::config::WebConfig {
        crate::config::WebConfig {
            skin: self.skin.or_else(|| defaults.skin.clone()),
        }
    }
}

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialWorkspaceTrustConfig {
    pub default_level: Option<crate::config::DefaultTrustLevel>,
}

impl Merge for PartialWorkspaceTrustConfig {
    fn merge_from(&mut self, other: &Self) {
        self.default_level.merge_from(&other.default_level);
    }
}

impl From<&crate::config::WorkspaceTrustConfig> for PartialWorkspaceTrustConfig {
    fn from(cfg: &crate::config::WorkspaceTrustConfig) -> Self {
        Self {
            default_level: Some(cfg.default_level),
        }
    }
}

impl PartialWorkspaceTrustConfig {
    pub fn resolve(
        self,
        defaults: &crate::config::WorkspaceTrustConfig,
    ) -> crate::config::WorkspaceTrustConfig {
        crate::config::WorkspaceTrustConfig {
            default_level: self.default_level.unwrap_or(defaults.default_level),
        }
    }
}

/// Partial terminal configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialTerminalConfig {
    pub jump_to_end_on_output: Option<bool>,
    pub shell: Option<crate::config::TerminalShellConfig>,
    pub skip_app_execution_alias: Option<bool>,
    pub resume_agents: Option<bool>,
    pub resume_programs: Option<bool>,
    pub resume_programs_as_root: Option<bool>,
    pub mouse_drag_selects: Option<bool>,
    pub mouse_forwarding: Option<crate::config::TerminalMouseForwarding>,
    pub kitty_graphics: Option<bool>,
    pub advertise_image_support: Option<crate::config::TerminalImageAdvertising>,
    pub graphics: Option<crate::config::TerminalGraphics>,
    pub close_on_exit: Option<bool>,
    pub pass_ctrl_v_without_text: Option<bool>,
    pub clipboard_write: Option<bool>,
}

impl Merge for PartialTerminalConfig {
    fn merge_from(&mut self, other: &Self) {
        self.jump_to_end_on_output
            .merge_from(&other.jump_to_end_on_output);
        self.shell.merge_from(&other.shell);
        self.skip_app_execution_alias
            .merge_from(&other.skip_app_execution_alias);
        self.resume_agents.merge_from(&other.resume_agents);
        self.resume_programs.merge_from(&other.resume_programs);
        self.resume_programs_as_root
            .merge_from(&other.resume_programs_as_root);
        self.mouse_drag_selects
            .merge_from(&other.mouse_drag_selects);
        self.mouse_forwarding.merge_from(&other.mouse_forwarding);
        self.kitty_graphics.merge_from(&other.kitty_graphics);
        self.advertise_image_support
            .merge_from(&other.advertise_image_support);
        self.graphics.merge_from(&other.graphics);
        self.close_on_exit.merge_from(&other.close_on_exit);
        self.pass_ctrl_v_without_text
            .merge_from(&other.pass_ctrl_v_without_text);
        self.clipboard_write.merge_from(&other.clipboard_write);
    }
}

/// Partial search-defaults configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialSearchConfig {
    pub case_sensitive: Option<bool>,
    pub whole_word: Option<bool>,
    pub regex: Option<bool>,
    pub confirm_each: Option<bool>,
}

impl Merge for PartialSearchConfig {
    fn merge_from(&mut self, other: &Self) {
        self.case_sensitive.merge_from(&other.case_sensitive);
        self.whole_word.merge_from(&other.whole_word);
        self.regex.merge_from(&other.regex);
        self.confirm_each.merge_from(&other.confirm_each);
    }
}

/// Partial warnings configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialWarningsConfig {
    pub show_status_indicator: Option<bool>,
}

impl Merge for PartialWarningsConfig {
    fn merge_from(&mut self, other: &Self) {
        self.show_status_indicator
            .merge_from(&other.show_status_indicator);
    }
}

/// Partial packages configuration for plugin/theme package management.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialPackagesConfig {
    pub sources: Option<Vec<String>>,
}

impl Merge for PartialPackagesConfig {
    fn merge_from(&mut self, other: &Self) {
        self.sources.merge_from(&other.sources);
    }
}

/// Partial plugin configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialPluginConfig {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub enabled: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<std::path::PathBuf>,
    /// Plugin-specific settings, shape defined by the plugin's schema sidecar.
    /// Object values from lower layers are deep-merged on a key-by-key basis;
    /// non-object values are replaced wholesale (matching how the layered
    /// config docs describe "lists are replaced, objects are deep-merged").
    #[serde(skip_serializing_if = "serde_json::Value::is_null", default)]
    pub settings: serde_json::Value,
}

fn merge_json_values(target: &mut serde_json::Value, other: &serde_json::Value) {
    match (target, other) {
        (serde_json::Value::Object(t_map), serde_json::Value::Object(o_map)) => {
            for (k, v) in o_map {
                match t_map.get_mut(k) {
                    Some(existing) => merge_json_values(existing, v),
                    None => {
                        t_map.insert(k.clone(), v.clone());
                    }
                }
            }
        }
        (t @ serde_json::Value::Null, o) if !o.is_null() => *t = o.clone(),
        _ => {}
    }
}

impl Merge for PartialPluginConfig {
    fn merge_from(&mut self, other: &Self) {
        self.enabled.merge_from(&other.enabled);
        self.path.merge_from(&other.path);
        merge_json_values(&mut self.settings, &other.settings);
    }
}

/// Partial language configuration.
#[derive(Debug, Clone, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct PartialLanguageConfig {
    pub extensions: Option<Vec<String>>,
    pub filenames: Option<Vec<String>>,
    pub grammar: Option<String>,
    pub comment_prefix: Option<String>,
    pub block_comment_start: Option<String>,
    pub block_comment_end: Option<String>,
    pub auto_indent: Option<bool>,
    pub auto_close: Option<bool>,
    pub auto_surround: Option<bool>,
    pub textmate_grammar: Option<std::path::PathBuf>,
    pub show_whitespace_tabs: Option<bool>,
    pub line_wrap: Option<bool>,
    pub wrap_column: Option<Option<usize>>,
    pub page_view: Option<bool>,
    pub page_width: Option<Option<usize>>,
    pub use_tabs: Option<bool>,
    pub tab_size: Option<usize>,
    pub formatter: Option<FormatterConfig>,
    pub format_on_save: Option<bool>,
    pub on_save: Option<Vec<OnSaveAction>>,
    pub word_characters: Option<Option<String>>,
    pub indent: Option<crate::config::IndentRulesConfig>,
    pub indentation_guide: Option<bool>,
    pub edit_rules: Option<Vec<fresh_core::edit_rules::ConfiguredEditRule>>,
}

impl Merge for PartialLanguageConfig {
    fn merge_from(&mut self, other: &Self) {
        self.extensions.merge_from(&other.extensions);
        self.filenames.merge_from(&other.filenames);
        self.grammar.merge_from(&other.grammar);
        self.comment_prefix.merge_from(&other.comment_prefix);
        self.block_comment_start
            .merge_from(&other.block_comment_start);
        self.block_comment_end.merge_from(&other.block_comment_end);
        self.auto_indent.merge_from(&other.auto_indent);
        self.auto_close.merge_from(&other.auto_close);
        self.auto_surround.merge_from(&other.auto_surround);
        self.textmate_grammar.merge_from(&other.textmate_grammar);
        self.show_whitespace_tabs
            .merge_from(&other.show_whitespace_tabs);
        self.line_wrap.merge_from(&other.line_wrap);
        self.wrap_column.merge_from(&other.wrap_column);
        self.page_view.merge_from(&other.page_view);
        self.page_width.merge_from(&other.page_width);
        self.use_tabs.merge_from(&other.use_tabs);
        self.tab_size.merge_from(&other.tab_size);
        self.formatter.merge_from(&other.formatter);
        self.format_on_save.merge_from(&other.format_on_save);
        self.on_save.merge_from(&other.on_save);
        self.word_characters.merge_from(&other.word_characters);
        self.indent.merge_from(&other.indent);
        self.indentation_guide.merge_from(&other.indentation_guide);
        // A higher layer's list replaces a lower one's, like other arrays.
        self.edit_rules.merge_from(&other.edit_rules);
    }
}

// Conversion traits for resolving partial configs to concrete configs

impl From<&crate::config::EditorConfig> for PartialEditorConfig {
    fn from(cfg: &crate::config::EditorConfig) -> Self {
        Self {
            use_tabs: Some(cfg.use_tabs),
            tab_size: Some(cfg.tab_size),
            auto_indent: Some(cfg.auto_indent),
            auto_close: Some(cfg.auto_close),
            auto_surround: Some(cfg.auto_surround),
            virtual_space: Some(cfg.virtual_space),
            animations: Some(cfg.animations),
            cursor_jump_animation: Some(cfg.cursor_jump_animation),
            viewport_edge_fade: Some(cfg.viewport_edge_fade),
            line_numbers: Some(cfg.line_numbers),
            relative_line_numbers: Some(cfg.relative_line_numbers),
            scroll_offset: Some(cfg.scroll_offset),
            syntax_highlighting: Some(cfg.syntax_highlighting),
            highlight_current_line: Some(cfg.highlight_current_line),
            highlight_occurrences: Some(cfg.highlight_occurrences),
            hide_current_line_on_selection: Some(cfg.hide_current_line_on_selection),
            highlight_current_column: Some(cfg.highlight_current_column),
            line_wrap: Some(cfg.line_wrap),
            wrap_indent: Some(cfg.wrap_indent),
            wrap_column: Some(cfg.wrap_column),
            page_width: Some(cfg.page_width),
            snapshot_interval: Some(cfg.snapshot_interval),
            large_file_threshold_bytes: Some(cfg.large_file_threshold_bytes),
            estimated_line_length: Some(cfg.estimated_line_length),
            enable_inlay_hints: Some(cfg.enable_inlay_hints),
            enable_semantic_tokens_full: Some(cfg.enable_semantic_tokens_full),
            diagnostics_inline_text: Some(cfg.diagnostics_inline_text),
            recovery_enabled: Some(cfg.recovery_enabled),
            auto_recovery_save_interval_secs: Some(cfg.auto_recovery_save_interval_secs),
            auto_save_enabled: Some(cfg.auto_save_enabled),
            auto_save_interval_secs: Some(cfg.auto_save_interval_secs),
            hot_exit: Some(cfg.hot_exit),
            confirm_quit: Some(cfg.confirm_quit),
            restore_previous_session: Some(cfg.restore_previous_session),
            skip_session_restore_when_files_passed: Some(
                cfg.skip_session_restore_when_files_passed,
            ),
            resume_in_terminal: Some(cfg.resume_in_terminal),
            ephemeral_file_patterns: Some(cfg.ephemeral_file_patterns.clone()),
            auto_create_empty_buffer_on_last_buffer_close: Some(
                cfg.auto_create_empty_buffer_on_last_buffer_close,
            ),
            highlight_context_bytes: Some(cfg.highlight_context_bytes),
            mouse_wheel_scroll_lines: Some(cfg.mouse_wheel_scroll_lines),
            smooth_scroll: Some(cfg.smooth_scroll),
            mouse_hover_enabled: Some(cfg.mouse_hover_enabled),
            mouse_hover_delay_ms: Some(cfg.mouse_hover_delay_ms),
            double_click_time_ms: Some(cfg.double_click_time_ms),
            auto_revert_poll_interval_ms: Some(cfg.auto_revert_poll_interval_ms),
            read_concurrency: Some(cfg.read_concurrency),
            file_tree_poll_interval_ms: Some(cfg.file_tree_poll_interval_ms),
            default_line_ending: Some(cfg.default_line_ending.clone()),
            trim_trailing_whitespace_on_save: Some(cfg.trim_trailing_whitespace_on_save),
            ensure_final_newline_on_save: Some(cfg.ensure_final_newline_on_save),
            auto_read_only: Some(cfg.auto_read_only),
            highlight_matching_brackets: Some(cfg.highlight_matching_brackets),
            rainbow_brackets: Some(cfg.rainbow_brackets),
            cursor_style: Some(cfg.cursor_style),
            bidi_reordering: Some(cfg.bidi_reordering),
            keyboard_disambiguate_escape_codes: Some(cfg.keyboard_disambiguate_escape_codes),
            keyboard_report_event_types: Some(cfg.keyboard_report_event_types),
            keyboard_report_alternate_keys: Some(cfg.keyboard_report_alternate_keys),
            keyboard_report_all_keys_as_escape_codes: Some(
                cfg.keyboard_report_all_keys_as_escape_codes,
            ),
            completion_popup_auto_show: Some(cfg.completion_popup_auto_show),
            quick_suggestions: Some(cfg.quick_suggestions),
            quick_suggestions_delay_ms: Some(cfg.quick_suggestions_delay_ms),
            suggest_on_trigger_characters: Some(cfg.suggest_on_trigger_characters),
            show_menu_bar: Some(cfg.show_menu_bar),
            screensaver_enabled: Some(cfg.screensaver_enabled),
            screensaver_idle_minutes: Some(cfg.screensaver_idle_minutes),
            menu_bar_mnemonics: Some(cfg.menu_bar_mnemonics),
            show_tab_bar: Some(cfg.show_tab_bar),
            auto_hide_tab_bar: Some(cfg.auto_hide_tab_bar),
            show_status_bar: Some(cfg.show_status_bar),
            status_bar: Some(cfg.status_bar.clone()),
            search: Some(PartialSearchConfig::from(&cfg.search)),
            show_prompt_line: Some(cfg.show_prompt_line),
            show_vertical_scrollbar: Some(cfg.show_vertical_scrollbar),
            show_horizontal_scrollbar: Some(cfg.show_horizontal_scrollbar),
            show_tilde: Some(cfg.show_tilde),
            nerd_font_icons: Some(cfg.nerd_font_icons),
            use_terminal_bg: Some(cfg.use_terminal_bg),
            set_window_title: Some(cfg.set_window_title),
            terminal_auto_title: Some(cfg.terminal_auto_title),
            rulers: Some(cfg.rulers.clone()),
            indentation_guide: Some(cfg.indentation_guide),
            indentation_guide_glyph: Some(cfg.indentation_guide_glyph.clone()),
            rainbow_indentation: Some(cfg.rainbow_indentation),
            external_image_programs: Some(cfg.external_image_programs),
            whitespace_show: Some(cfg.whitespace_show),
            whitespace_spaces_leading: Some(cfg.whitespace_spaces_leading),
            whitespace_spaces_inner: Some(cfg.whitespace_spaces_inner),
            whitespace_spaces_trailing: Some(cfg.whitespace_spaces_trailing),
            whitespace_tabs_leading: Some(cfg.whitespace_tabs_leading),
            whitespace_tabs_inner: Some(cfg.whitespace_tabs_inner),
            whitespace_tabs_trailing: Some(cfg.whitespace_tabs_trailing),
            whitespace_newlines: Some(cfg.whitespace_newlines),
            whitespace_carriage_returns: Some(cfg.whitespace_carriage_returns),
            whitespace_in_selection: Some(cfg.whitespace_in_selection),
        }
    }
}

impl PartialEditorConfig {
    /// Resolve this partial config to a concrete EditorConfig using defaults.
    pub fn resolve(self, defaults: &crate::config::EditorConfig) -> crate::config::EditorConfig {
        crate::config::EditorConfig {
            use_tabs: self.use_tabs.unwrap_or(defaults.use_tabs),
            tab_size: self.tab_size.unwrap_or(defaults.tab_size),
            auto_indent: self.auto_indent.unwrap_or(defaults.auto_indent),
            auto_close: self.auto_close.unwrap_or(defaults.auto_close),
            auto_surround: self.auto_surround.unwrap_or(defaults.auto_surround),
            virtual_space: self.virtual_space.unwrap_or(defaults.virtual_space),
            animations: self.animations.unwrap_or(defaults.animations),
            cursor_jump_animation: self
                .cursor_jump_animation
                .unwrap_or(defaults.cursor_jump_animation),
            viewport_edge_fade: self
                .viewport_edge_fade
                .unwrap_or(defaults.viewport_edge_fade),
            line_numbers: self.line_numbers.unwrap_or(defaults.line_numbers),
            relative_line_numbers: self
                .relative_line_numbers
                .unwrap_or(defaults.relative_line_numbers),
            scroll_offset: self.scroll_offset.unwrap_or(defaults.scroll_offset),
            syntax_highlighting: self
                .syntax_highlighting
                .unwrap_or(defaults.syntax_highlighting),
            highlight_current_line: self
                .highlight_current_line
                .unwrap_or(defaults.highlight_current_line),
            highlight_occurrences: self
                .highlight_occurrences
                .unwrap_or(defaults.highlight_occurrences),
            hide_current_line_on_selection: self
                .hide_current_line_on_selection
                .unwrap_or(defaults.hide_current_line_on_selection),
            highlight_current_column: self
                .highlight_current_column
                .unwrap_or(defaults.highlight_current_column),
            line_wrap: self.line_wrap.unwrap_or(defaults.line_wrap),
            wrap_indent: self.wrap_indent.unwrap_or(defaults.wrap_indent),
            wrap_column: self.wrap_column.unwrap_or(defaults.wrap_column),
            page_width: self.page_width.unwrap_or(defaults.page_width),
            snapshot_interval: self.snapshot_interval.unwrap_or(defaults.snapshot_interval),
            large_file_threshold_bytes: self
                .large_file_threshold_bytes
                .unwrap_or(defaults.large_file_threshold_bytes),
            estimated_line_length: self
                .estimated_line_length
                .unwrap_or(defaults.estimated_line_length),
            enable_inlay_hints: self
                .enable_inlay_hints
                .unwrap_or(defaults.enable_inlay_hints),
            enable_semantic_tokens_full: self
                .enable_semantic_tokens_full
                .unwrap_or(defaults.enable_semantic_tokens_full),
            diagnostics_inline_text: self
                .diagnostics_inline_text
                .unwrap_or(defaults.diagnostics_inline_text),
            recovery_enabled: self.recovery_enabled.unwrap_or(defaults.recovery_enabled),
            auto_recovery_save_interval_secs: self
                .auto_recovery_save_interval_secs
                .unwrap_or(defaults.auto_recovery_save_interval_secs),
            auto_save_enabled: self.auto_save_enabled.unwrap_or(defaults.auto_save_enabled),
            auto_save_interval_secs: self
                .auto_save_interval_secs
                .unwrap_or(defaults.auto_save_interval_secs),
            hot_exit: self.hot_exit.unwrap_or(defaults.hot_exit),
            confirm_quit: self.confirm_quit.unwrap_or(defaults.confirm_quit),
            restore_previous_session: self
                .restore_previous_session
                .unwrap_or(defaults.restore_previous_session),
            skip_session_restore_when_files_passed: self
                .skip_session_restore_when_files_passed
                .unwrap_or(defaults.skip_session_restore_when_files_passed),
            resume_in_terminal: self
                .resume_in_terminal
                .unwrap_or(defaults.resume_in_terminal),
            ephemeral_file_patterns: self
                .ephemeral_file_patterns
                .unwrap_or_else(|| defaults.ephemeral_file_patterns.clone()),
            auto_create_empty_buffer_on_last_buffer_close: self
                .auto_create_empty_buffer_on_last_buffer_close
                .unwrap_or(defaults.auto_create_empty_buffer_on_last_buffer_close),
            highlight_context_bytes: self
                .highlight_context_bytes
                .unwrap_or(defaults.highlight_context_bytes),
            mouse_wheel_scroll_lines: self
                .mouse_wheel_scroll_lines
                .unwrap_or(defaults.mouse_wheel_scroll_lines),
            smooth_scroll: self.smooth_scroll.unwrap_or(defaults.smooth_scroll),
            mouse_hover_enabled: self
                .mouse_hover_enabled
                .unwrap_or(defaults.mouse_hover_enabled),
            mouse_hover_delay_ms: self
                .mouse_hover_delay_ms
                .unwrap_or(defaults.mouse_hover_delay_ms),
            double_click_time_ms: self
                .double_click_time_ms
                .unwrap_or(defaults.double_click_time_ms),
            auto_revert_poll_interval_ms: self
                .auto_revert_poll_interval_ms
                .unwrap_or(defaults.auto_revert_poll_interval_ms),
            read_concurrency: self.read_concurrency.unwrap_or(defaults.read_concurrency),
            file_tree_poll_interval_ms: self
                .file_tree_poll_interval_ms
                .unwrap_or(defaults.file_tree_poll_interval_ms),
            default_line_ending: self
                .default_line_ending
                .unwrap_or(defaults.default_line_ending.clone()),
            trim_trailing_whitespace_on_save: self
                .trim_trailing_whitespace_on_save
                .unwrap_or(defaults.trim_trailing_whitespace_on_save),
            ensure_final_newline_on_save: self
                .ensure_final_newline_on_save
                .unwrap_or(defaults.ensure_final_newline_on_save),
            auto_read_only: self.auto_read_only.unwrap_or(defaults.auto_read_only),
            highlight_matching_brackets: self
                .highlight_matching_brackets
                .unwrap_or(defaults.highlight_matching_brackets),
            rainbow_brackets: self.rainbow_brackets.unwrap_or(defaults.rainbow_brackets),
            cursor_style: self.cursor_style.unwrap_or(defaults.cursor_style),
            bidi_reordering: self.bidi_reordering.unwrap_or(defaults.bidi_reordering),
            keyboard_disambiguate_escape_codes: self
                .keyboard_disambiguate_escape_codes
                .unwrap_or(defaults.keyboard_disambiguate_escape_codes),
            keyboard_report_event_types: self
                .keyboard_report_event_types
                .unwrap_or(defaults.keyboard_report_event_types),
            keyboard_report_alternate_keys: self
                .keyboard_report_alternate_keys
                .unwrap_or(defaults.keyboard_report_alternate_keys),
            keyboard_report_all_keys_as_escape_codes: self
                .keyboard_report_all_keys_as_escape_codes
                .unwrap_or(defaults.keyboard_report_all_keys_as_escape_codes),
            completion_popup_auto_show: self
                .completion_popup_auto_show
                .unwrap_or(defaults.completion_popup_auto_show),
            quick_suggestions: self.quick_suggestions.unwrap_or(defaults.quick_suggestions),
            quick_suggestions_delay_ms: self
                .quick_suggestions_delay_ms
                .unwrap_or(defaults.quick_suggestions_delay_ms),
            suggest_on_trigger_characters: self
                .suggest_on_trigger_characters
                .unwrap_or(defaults.suggest_on_trigger_characters),
            show_menu_bar: self.show_menu_bar.unwrap_or(defaults.show_menu_bar),
            screensaver_enabled: self
                .screensaver_enabled
                .unwrap_or(defaults.screensaver_enabled),
            screensaver_idle_minutes: self
                .screensaver_idle_minutes
                .unwrap_or(defaults.screensaver_idle_minutes),
            menu_bar_mnemonics: self
                .menu_bar_mnemonics
                .unwrap_or(defaults.menu_bar_mnemonics),
            show_tab_bar: self.show_tab_bar.unwrap_or(defaults.show_tab_bar),
            auto_hide_tab_bar: self.auto_hide_tab_bar.unwrap_or(defaults.auto_hide_tab_bar),
            show_status_bar: self.show_status_bar.unwrap_or(defaults.show_status_bar),
            status_bar: self
                .status_bar
                .unwrap_or_else(|| defaults.status_bar.clone()),
            search: self
                .search
                .map(|e| e.resolve(&defaults.search))
                .unwrap_or_else(|| defaults.search.clone()),
            show_prompt_line: self.show_prompt_line.unwrap_or(defaults.show_prompt_line),
            show_vertical_scrollbar: self
                .show_vertical_scrollbar
                .unwrap_or(defaults.show_vertical_scrollbar),
            show_horizontal_scrollbar: self
                .show_horizontal_scrollbar
                .unwrap_or(defaults.show_horizontal_scrollbar),
            show_tilde: self.show_tilde.unwrap_or(defaults.show_tilde),
            nerd_font_icons: self.nerd_font_icons.unwrap_or(defaults.nerd_font_icons),
            use_terminal_bg: self.use_terminal_bg.unwrap_or(defaults.use_terminal_bg),
            set_window_title: self.set_window_title.unwrap_or(defaults.set_window_title),
            terminal_auto_title: self
                .terminal_auto_title
                .unwrap_or(defaults.terminal_auto_title),
            rulers: self.rulers.unwrap_or_else(|| defaults.rulers.clone()),
            indentation_guide: self.indentation_guide.unwrap_or(defaults.indentation_guide),
            indentation_guide_glyph: self
                .indentation_guide_glyph
                .map(|glyph| crate::config::normalize_indentation_guide_glyph(&glyph))
                .unwrap_or_else(|| defaults.indentation_guide_glyph.clone()),
            rainbow_indentation: self
                .rainbow_indentation
                .unwrap_or(defaults.rainbow_indentation),
            external_image_programs: self
                .external_image_programs
                .unwrap_or(defaults.external_image_programs),
            whitespace_show: self.whitespace_show.unwrap_or(defaults.whitespace_show),
            whitespace_spaces_leading: self
                .whitespace_spaces_leading
                .unwrap_or(defaults.whitespace_spaces_leading),
            whitespace_spaces_inner: self
                .whitespace_spaces_inner
                .unwrap_or(defaults.whitespace_spaces_inner),
            whitespace_spaces_trailing: self
                .whitespace_spaces_trailing
                .unwrap_or(defaults.whitespace_spaces_trailing),
            whitespace_tabs_leading: self
                .whitespace_tabs_leading
                .unwrap_or(defaults.whitespace_tabs_leading),
            whitespace_tabs_inner: self
                .whitespace_tabs_inner
                .unwrap_or(defaults.whitespace_tabs_inner),
            whitespace_tabs_trailing: self
                .whitespace_tabs_trailing
                .unwrap_or(defaults.whitespace_tabs_trailing),
            whitespace_newlines: self
                .whitespace_newlines
                .unwrap_or(defaults.whitespace_newlines),
            whitespace_carriage_returns: self
                .whitespace_carriage_returns
                .unwrap_or(defaults.whitespace_carriage_returns),
            whitespace_in_selection: self
                .whitespace_in_selection
                .unwrap_or(defaults.whitespace_in_selection),
        }
    }
}

impl From<&FileExplorerConfig> for PartialFileExplorerConfig {
    fn from(cfg: &FileExplorerConfig) -> Self {
        Self {
            respect_gitignore: Some(cfg.respect_gitignore),
            show_hidden: Some(cfg.show_hidden),
            show_gitignored: Some(cfg.show_gitignored),
            custom_ignore_patterns: Some(cfg.custom_ignore_patterns.clone()),
            width: Some(cfg.width),
            preview_tabs: Some(cfg.preview_tabs),
            side: Some(cfg.side),
            follow_active_buffer: Some(cfg.follow_active_buffer),
            auto_open_on_last_buffer_close: Some(cfg.auto_open_on_last_buffer_close),
            compact_directories: Some(cfg.compact_directories),
            tree_indicator_collapsed: Some(cfg.tree_indicator_collapsed.clone()),
            tree_indicator_expanded: Some(cfg.tree_indicator_expanded.clone()),
        }
    }
}

impl PartialFileExplorerConfig {
    pub fn resolve(self, defaults: &FileExplorerConfig) -> FileExplorerConfig {
        FileExplorerConfig {
            respect_gitignore: self.respect_gitignore.unwrap_or(defaults.respect_gitignore),
            show_hidden: self.show_hidden.unwrap_or(defaults.show_hidden),
            show_gitignored: self.show_gitignored.unwrap_or(defaults.show_gitignored),
            custom_ignore_patterns: self
                .custom_ignore_patterns
                .unwrap_or_else(|| defaults.custom_ignore_patterns.clone()),
            width: self.width.unwrap_or(defaults.width),
            preview_tabs: self.preview_tabs.unwrap_or(defaults.preview_tabs),
            side: self.side.unwrap_or(defaults.side),
            follow_active_buffer: self
                .follow_active_buffer
                .unwrap_or(defaults.follow_active_buffer),
            auto_open_on_last_buffer_close: self
                .auto_open_on_last_buffer_close
                .unwrap_or(defaults.auto_open_on_last_buffer_close),
            compact_directories: self
                .compact_directories
                .unwrap_or(defaults.compact_directories),
            tree_indicator_collapsed: self
                .tree_indicator_collapsed
                .unwrap_or_else(|| defaults.tree_indicator_collapsed.clone()),
            tree_indicator_expanded: self
                .tree_indicator_expanded
                .unwrap_or_else(|| defaults.tree_indicator_expanded.clone()),
        }
    }
}

impl From<&FileBrowserConfig> for PartialFileBrowserConfig {
    fn from(cfg: &FileBrowserConfig) -> Self {
        Self {
            show_hidden: Some(cfg.show_hidden),
        }
    }
}

impl PartialFileBrowserConfig {
    pub fn resolve(self, defaults: &FileBrowserConfig) -> FileBrowserConfig {
        FileBrowserConfig {
            show_hidden: self.show_hidden.unwrap_or(defaults.show_hidden),
        }
    }
}

impl From<&ClipboardConfig> for PartialClipboardConfig {
    fn from(cfg: &ClipboardConfig) -> Self {
        Self {
            use_osc52: Some(cfg.use_osc52),
            use_system_clipboard: Some(cfg.use_system_clipboard),
        }
    }
}

impl PartialClipboardConfig {
    pub fn resolve(self, defaults: &ClipboardConfig) -> ClipboardConfig {
        ClipboardConfig {
            use_osc52: self.use_osc52.unwrap_or(defaults.use_osc52),
            use_system_clipboard: self
                .use_system_clipboard
                .unwrap_or(defaults.use_system_clipboard),
        }
    }
}

impl From<&TerminalConfig> for PartialTerminalConfig {
    fn from(cfg: &TerminalConfig) -> Self {
        Self {
            jump_to_end_on_output: Some(cfg.jump_to_end_on_output),
            shell: cfg.shell.clone(),
            skip_app_execution_alias: Some(cfg.skip_app_execution_alias),
            resume_agents: Some(cfg.resume_agents),
            resume_programs: Some(cfg.resume_programs),
            resume_programs_as_root: Some(cfg.resume_programs_as_root),
            mouse_drag_selects: Some(cfg.mouse_drag_selects),
            mouse_forwarding: Some(cfg.mouse_forwarding),
            kitty_graphics: Some(cfg.kitty_graphics),
            advertise_image_support: Some(cfg.advertise_image_support),
            graphics: Some(cfg.graphics),
            close_on_exit: Some(cfg.close_on_exit),
            pass_ctrl_v_without_text: Some(cfg.pass_ctrl_v_without_text),
            clipboard_write: Some(cfg.clipboard_write),
        }
    }
}

impl PartialTerminalConfig {
    pub fn resolve(self, defaults: &TerminalConfig) -> TerminalConfig {
        TerminalConfig {
            jump_to_end_on_output: self
                .jump_to_end_on_output
                .unwrap_or(defaults.jump_to_end_on_output),
            shell: self.shell.or_else(|| defaults.shell.clone()),
            skip_app_execution_alias: self
                .skip_app_execution_alias
                .unwrap_or(defaults.skip_app_execution_alias),
            resume_agents: self.resume_agents.unwrap_or(defaults.resume_agents),
            resume_programs: self.resume_programs.unwrap_or(defaults.resume_programs),
            resume_programs_as_root: self
                .resume_programs_as_root
                .unwrap_or(defaults.resume_programs_as_root),
            mouse_drag_selects: self
                .mouse_drag_selects
                .unwrap_or(defaults.mouse_drag_selects),
            mouse_forwarding: self.mouse_forwarding.unwrap_or(defaults.mouse_forwarding),
            kitty_graphics: self.kitty_graphics.unwrap_or(defaults.kitty_graphics),
            advertise_image_support: self
                .advertise_image_support
                .unwrap_or(defaults.advertise_image_support),
            graphics: self.graphics.unwrap_or(defaults.graphics),
            close_on_exit: self.close_on_exit.unwrap_or(defaults.close_on_exit),
            pass_ctrl_v_without_text: self
                .pass_ctrl_v_without_text
                .unwrap_or(defaults.pass_ctrl_v_without_text),
            clipboard_write: self.clipboard_write.unwrap_or(defaults.clipboard_write),
        }
    }
}

impl From<&crate::config::SearchConfig> for PartialSearchConfig {
    fn from(cfg: &crate::config::SearchConfig) -> Self {
        Self {
            case_sensitive: Some(cfg.case_sensitive),
            whole_word: Some(cfg.whole_word),
            regex: Some(cfg.regex),
            confirm_each: Some(cfg.confirm_each),
        }
    }
}

impl PartialSearchConfig {
    pub fn resolve(self, defaults: &crate::config::SearchConfig) -> crate::config::SearchConfig {
        crate::config::SearchConfig {
            case_sensitive: self.case_sensitive.unwrap_or(defaults.case_sensitive),
            whole_word: self.whole_word.unwrap_or(defaults.whole_word),
            regex: self.regex.unwrap_or(defaults.regex),
            confirm_each: self.confirm_each.unwrap_or(defaults.confirm_each),
        }
    }
}

impl From<&WarningsConfig> for PartialWarningsConfig {
    fn from(cfg: &WarningsConfig) -> Self {
        Self {
            show_status_indicator: Some(cfg.show_status_indicator),
        }
    }
}

impl PartialWarningsConfig {
    pub fn resolve(self, defaults: &WarningsConfig) -> WarningsConfig {
        WarningsConfig {
            show_status_indicator: self
                .show_status_indicator
                .unwrap_or(defaults.show_status_indicator),
        }
    }
}

impl From<&crate::config::PackagesConfig> for PartialPackagesConfig {
    fn from(cfg: &crate::config::PackagesConfig) -> Self {
        Self {
            sources: Some(cfg.sources.clone()),
        }
    }
}

impl PartialPackagesConfig {
    pub fn resolve(
        self,
        defaults: &crate::config::PackagesConfig,
    ) -> crate::config::PackagesConfig {
        crate::config::PackagesConfig {
            sources: self.sources.unwrap_or_else(|| defaults.sources.clone()),
        }
    }
}

impl From<&PluginConfig> for PartialPluginConfig {
    fn from(cfg: &PluginConfig) -> Self {
        Self {
            enabled: Some(cfg.enabled),
            path: cfg.path.clone(),
            settings: cfg.settings.clone(),
        }
    }
}

impl PartialPluginConfig {
    pub fn resolve(self, defaults: &PluginConfig) -> PluginConfig {
        let mut settings = self.settings;
        if settings.is_null() {
            settings = defaults.settings.clone();
        }
        PluginConfig {
            enabled: self.enabled.unwrap_or(defaults.enabled),
            path: self.path.or_else(|| defaults.path.clone()),
            settings,
        }
    }
}

impl From<&LanguageConfig> for PartialLanguageConfig {
    fn from(cfg: &LanguageConfig) -> Self {
        Self {
            extensions: Some(cfg.extensions.clone()),
            filenames: Some(cfg.filenames.clone()),
            grammar: Some(cfg.grammar.clone()),
            comment_prefix: cfg.comment_prefix.clone(),
            block_comment_start: cfg.block_comment_start.clone(),
            block_comment_end: cfg.block_comment_end.clone(),
            auto_indent: cfg.auto_indent,
            auto_close: cfg.auto_close,
            auto_surround: cfg.auto_surround,
            textmate_grammar: cfg.textmate_grammar.clone(),
            show_whitespace_tabs: Some(cfg.show_whitespace_tabs),
            line_wrap: cfg.line_wrap,
            wrap_column: Some(cfg.wrap_column),
            page_view: cfg.page_view,
            page_width: Some(cfg.page_width),
            use_tabs: cfg.use_tabs,
            tab_size: cfg.tab_size,
            formatter: cfg.formatter.clone(),
            format_on_save: Some(cfg.format_on_save),
            on_save: Some(cfg.on_save.clone()),
            word_characters: Some(cfg.word_characters.clone()),
            indent: cfg.indent.clone(),
            indentation_guide: cfg.indentation_guide,
            edit_rules: Some(cfg.edit_rules.clone()),
        }
    }
}

impl PartialLanguageConfig {
    pub fn resolve(self, defaults: &LanguageConfig) -> LanguageConfig {
        LanguageConfig {
            extensions: self
                .extensions
                .unwrap_or_else(|| defaults.extensions.clone()),
            filenames: self.filenames.unwrap_or_else(|| defaults.filenames.clone()),
            grammar: self.grammar.unwrap_or_else(|| defaults.grammar.clone()),
            comment_prefix: self
                .comment_prefix
                .or_else(|| defaults.comment_prefix.clone()),
            block_comment_start: self
                .block_comment_start
                .or_else(|| defaults.block_comment_start.clone()),
            block_comment_end: self
                .block_comment_end
                .or_else(|| defaults.block_comment_end.clone()),
            auto_indent: self.auto_indent.or(defaults.auto_indent),
            auto_close: self.auto_close.or(defaults.auto_close),
            auto_surround: self.auto_surround.or(defaults.auto_surround),
            textmate_grammar: self
                .textmate_grammar
                .or_else(|| defaults.textmate_grammar.clone()),
            show_whitespace_tabs: self
                .show_whitespace_tabs
                .unwrap_or(defaults.show_whitespace_tabs),
            line_wrap: self.line_wrap.or(defaults.line_wrap),
            wrap_column: self.wrap_column.unwrap_or(defaults.wrap_column),
            page_view: self.page_view.or(defaults.page_view),
            page_width: self.page_width.unwrap_or(defaults.page_width),
            use_tabs: self.use_tabs.or(defaults.use_tabs),
            tab_size: self.tab_size.or(defaults.tab_size),
            formatter: self.formatter.or_else(|| defaults.formatter.clone()),
            format_on_save: self.format_on_save.unwrap_or(defaults.format_on_save),
            on_save: self.on_save.unwrap_or_else(|| defaults.on_save.clone()),
            word_characters: self
                .word_characters
                .unwrap_or_else(|| defaults.word_characters.clone()),
            indent: self.indent.or_else(|| defaults.indent.clone()),
            indentation_guide: self.indentation_guide.or(defaults.indentation_guide),
            edit_rules: self
                .edit_rules
                .unwrap_or_else(|| defaults.edit_rules.clone()),
        }
    }
}

impl From<&crate::config::Config> for PartialConfig {
    fn from(cfg: &crate::config::Config) -> Self {
        Self {
            version: Some(cfg.version),
            theme: Some(cfg.theme.clone()),
            locale: cfg.locale.0.clone(),
            check_for_updates: Some(cfg.check_for_updates),
            self_update: Some(cfg.self_update),
            auto_attach: Some(cfg.auto_attach),
            open_last_workspace: Some(cfg.open_last_workspace),
            editor: Some(PartialEditorConfig::from(&cfg.editor)),
            file_explorer: Some(PartialFileExplorerConfig::from(&cfg.file_explorer)),
            file_browser: Some(PartialFileBrowserConfig::from(&cfg.file_browser)),
            clipboard: Some(PartialClipboardConfig::from(&cfg.clipboard)),
            sidebar: Some(PartialSidebarConfig::from(&cfg.sidebar)),
            terminal: Some(PartialTerminalConfig::from(&cfg.terminal)),
            keybindings: Some(cfg.keybindings.clone()),
            keybinding_maps: Some(cfg.keybinding_maps.clone()),
            active_keybinding_map: Some(cfg.active_keybinding_map.clone()),
            languages: Some(
                cfg.languages
                    .iter()
                    .map(|(k, v)| (k.clone(), PartialLanguageConfig::from(v)))
                    .collect(),
            ),
            default_language: cfg.default_language.clone(),
            lsp_enabled: Some(cfg.lsp_enabled),
            diagnostic_classes: Some(cfg.diagnostic_classes.clone()),
            code_action_menus: Some(cfg.code_action_menus.clone()),
            lsp: Some(
                cfg.lsp
                    .iter()
                    .map(|(k, v)| {
                        // Normalize to Single for 1-element arrays so that
                        // json_diff can compare object fields recursively
                        // (arrays are compared wholesale, not element-wise).
                        let lang_config = match v {
                            LspLanguageConfig::Multi(vec) if vec.len() == 1 => {
                                LspLanguageConfig::Single(Box::new(vec[0].clone()))
                            }
                            other => other.clone(),
                        };
                        (k.clone(), lang_config)
                    })
                    .collect(),
            ),
            universal_lsp: Some(
                cfg.universal_lsp
                    .iter()
                    .map(|(k, v)| {
                        let lang_config = match v {
                            LspLanguageConfig::Multi(vec) if vec.len() == 1 => {
                                LspLanguageConfig::Single(Box::new(vec[0].clone()))
                            }
                            other => other.clone(),
                        };
                        (k.clone(), lang_config)
                    })
                    .collect(),
            ),
            warnings: Some(PartialWarningsConfig::from(&cfg.warnings)),
            // Only include plugins that differ from defaults
            // Path is auto-discovered at runtime and should never be saved
            plugins: {
                let default_plugin = crate::config::PluginConfig::default();
                let non_default_plugins: HashMap<String, PartialPluginConfig> = cfg
                    .plugins
                    .iter()
                    .filter(|(_, v)| {
                        let settings_changed = match &v.settings {
                            serde_json::Value::Null => false,
                            serde_json::Value::Object(o) => !o.is_empty(),
                            _ => true,
                        };
                        v.enabled != default_plugin.enabled || settings_changed
                    })
                    .map(|(k, v)| {
                        (
                            k.clone(),
                            PartialPluginConfig {
                                enabled: Some(v.enabled),
                                path: None, // Don't save path - it's auto-discovered
                                settings: v.settings.clone(),
                            },
                        )
                    })
                    .collect();
                if non_default_plugins.is_empty() {
                    None
                } else {
                    Some(non_default_plugins)
                }
            },
            packages: Some(PartialPackagesConfig::from(&cfg.packages)),
            env: Some(cfg.env.clone()),
            web: Some(PartialWebConfig::from(&cfg.web)),
            workspace_trust: Some(PartialWorkspaceTrustConfig::from(&cfg.workspace_trust)),
            lsp_auto_start_unset: HashSet::new(),
            universal_lsp_auto_start_unset: HashSet::new(),
        }
    }
}

impl PartialConfig {
    /// Deserialize one config layer from its JSON.
    ///
    /// Same as `serde_json::from_value`, except that it notes which `lsp` /
    /// `universal_lsp` entries (a lone server) leave out `auto_start`, so
    /// they don't take serde's default of `true` blindly. Such an entry
    /// inherits `auto_start` from the next lower layer's entry for the same
    /// key (see [`Merge::merge_from`]); failing that, from the built-in
    /// server when the entry just tweaks it (no `command`, or the built-in's
    /// command); otherwise (a server the user defines) it defaults to
    /// `true`. Without this, adding just `initialization_options` to a
    /// built-in server would start it automatically.
    pub fn from_layer_value(value: serde_json::Value) -> Result<Self, serde_json::Error> {
        let mut partial: PartialConfig = serde_json::from_value(value.clone())?;
        for (field, servers_by_key, unset) in [
            ("lsp", &partial.lsp, &mut partial.lsp_auto_start_unset),
            (
                "universal_lsp",
                &partial.universal_lsp,
                &mut partial.universal_lsp_auto_start_unset,
            ),
        ] {
            let (Some(servers_by_key), Some(serde_json::Value::Object(raw_by_key))) =
                (servers_by_key.as_ref(), value.get(field))
            else {
                continue;
            };
            for (key, servers) in servers_by_key {
                // Only a lone server inherits; a list is the full server set.
                let raw = match raw_by_key.get(key) {
                    Some(serde_json::Value::Array(items)) if items.len() == 1 => &items[0],
                    Some(item @ serde_json::Value::Object(_)) => item,
                    _ => continue,
                };
                if servers.as_slice().len() == 1 && raw.get("auto_start").is_none() {
                    unset.insert(key.clone());
                }
            }
        }
        Ok(partial)
    }

    /// Resolve this partial config to a concrete Config using system defaults.
    pub fn resolve(self) -> crate::config::Config {
        let defaults = crate::config::Config::default();
        self.resolve_with_defaults(&defaults)
    }

    /// Resolve this partial config to a concrete Config using provided defaults.
    pub fn resolve_with_defaults(self, defaults: &crate::config::Config) -> crate::config::Config {
        // Resolve languages HashMap - merge with defaults
        let languages = {
            let mut result = defaults.languages.clone();
            if let Some(partial_langs) = self.languages {
                for (key, partial_lang) in partial_langs {
                    let default_lang = result.get(&key).cloned().unwrap_or_default();
                    result.insert(key, partial_lang.resolve(&default_lang));
                }
            }
            result
        };

        // Resolve lsp HashMap - merge with defaults
        // Each language can have one or more server configs.
        // User config (LspLanguageConfig) can be a single object or an array.
        let lsp = {
            let mut result = defaults.lsp.clone();
            if let Some(partial_lsp) = self.lsp {
                for (key, lang_config) in partial_lsp {
                    let user_configs = lang_config.into_vec();
                    if let Some(default_configs) = result.get(&key) {
                        let default_slice = default_configs.as_slice();
                        // For single-server user config, merge with the first default.
                        // For multi-server user config, replace entirely (user is
                        // explicitly configuring the full server list).
                        if user_configs.len() == 1 && default_slice.len() == 1 {
                            let mut user = user_configs.into_iter().next().unwrap();
                            inherit_builtin_auto_start(
                                &mut user,
                                &default_slice[0],
                                self.lsp_auto_start_unset.contains(&key),
                            );
                            let merged = user.merge_with_defaults(&default_slice[0]);
                            result.insert(key, LspLanguageConfig::Multi(vec![merged]));
                        } else {
                            result.insert(key, LspLanguageConfig::Multi(user_configs));
                        }
                    } else {
                        // New language not in defaults - use as-is
                        result.insert(key, LspLanguageConfig::Multi(user_configs));
                    }
                }
            }
            result
        };

        // Resolve universal_lsp HashMap - same merge strategy as lsp
        let universal_lsp = {
            let mut result = defaults.universal_lsp.clone();
            if let Some(partial_universal_lsp) = self.universal_lsp {
                for (key, lang_config) in partial_universal_lsp {
                    let user_configs = lang_config.into_vec();
                    if let Some(default_configs) = result.get(&key) {
                        let default_slice = default_configs.as_slice();
                        if user_configs.len() == 1 && default_slice.len() == 1 {
                            let mut user = user_configs.into_iter().next().unwrap();
                            inherit_builtin_auto_start(
                                &mut user,
                                &default_slice[0],
                                self.universal_lsp_auto_start_unset.contains(&key),
                            );
                            let merged = user.merge_with_defaults(&default_slice[0]);
                            result.insert(key, LspLanguageConfig::Multi(vec![merged]));
                        } else {
                            result.insert(key, LspLanguageConfig::Multi(user_configs));
                        }
                    } else {
                        result.insert(key, LspLanguageConfig::Multi(user_configs));
                    }
                }
            }
            result
        };

        // Resolve keybinding_maps HashMap - merge with defaults
        let keybinding_maps = {
            let mut result = defaults.keybinding_maps.clone();
            if let Some(partial_maps) = self.keybinding_maps {
                for (key, config) in partial_maps {
                    result.insert(key, config);
                }
            }
            result
        };

        // Resolve plugins HashMap - merge with defaults
        let plugins = {
            let mut result = defaults.plugins.clone();
            if let Some(partial_plugins) = self.plugins {
                for (key, partial_plugin) in partial_plugins {
                    let default_plugin = result.get(&key).cloned().unwrap_or_default();
                    result.insert(key, partial_plugin.resolve(&default_plugin));
                }
            }
            result
        };

        let mut config = crate::config::Config {
            version: self.version.unwrap_or(defaults.version),
            diagnostic_classes: self
                .diagnostic_classes
                .unwrap_or_else(|| defaults.diagnostic_classes.clone()),
            code_action_menus: self
                .code_action_menus
                .unwrap_or_else(|| defaults.code_action_menus.clone()),
            theme: self.theme.unwrap_or_else(|| defaults.theme.clone()),
            locale: crate::config::LocaleName::from(
                self.locale.or_else(|| defaults.locale.0.clone()),
            ),
            check_for_updates: self.check_for_updates.unwrap_or(defaults.check_for_updates),
            self_update: self.self_update.unwrap_or(defaults.self_update),
            auto_attach: self.auto_attach.unwrap_or(defaults.auto_attach),
            open_last_workspace: self
                .open_last_workspace
                .unwrap_or(defaults.open_last_workspace),
            editor: self
                .editor
                .map(|e| e.resolve(&defaults.editor))
                .unwrap_or_else(|| defaults.editor.clone()),
            file_explorer: self
                .file_explorer
                .map(|e| e.resolve(&defaults.file_explorer))
                .unwrap_or_else(|| defaults.file_explorer.clone()),
            file_browser: self
                .file_browser
                .map(|e| e.resolve(&defaults.file_browser))
                .unwrap_or_else(|| defaults.file_browser.clone()),
            sidebar: self
                .sidebar
                .map(|e| e.resolve(&defaults.sidebar))
                .unwrap_or_else(|| defaults.sidebar.clone()),
            clipboard: self
                .clipboard
                .map(|e| e.resolve(&defaults.clipboard))
                .unwrap_or_else(|| defaults.clipboard.clone()),
            terminal: self
                .terminal
                .map(|e| e.resolve(&defaults.terminal))
                .unwrap_or_else(|| defaults.terminal.clone()),
            keybindings: self
                .keybindings
                .unwrap_or_else(|| defaults.keybindings.clone()),
            keybinding_maps,
            active_keybinding_map: self
                .active_keybinding_map
                .unwrap_or_else(|| defaults.active_keybinding_map.clone()),
            languages,
            default_language: self
                .default_language
                .or_else(|| defaults.default_language.clone()),
            lsp_enabled: self.lsp_enabled.unwrap_or(defaults.lsp_enabled),
            lsp,
            universal_lsp,
            warnings: self
                .warnings
                .map(|e| e.resolve(&defaults.warnings))
                .unwrap_or_else(|| defaults.warnings.clone()),
            plugins,
            packages: self
                .packages
                .map(|e| e.resolve(&defaults.packages))
                .unwrap_or_else(|| defaults.packages.clone()),
            env: self.env.unwrap_or_else(|| defaults.env.clone()),
            web: self
                .web
                .map(|e| e.resolve(&defaults.web))
                .unwrap_or_else(|| defaults.web.clone()),
            workspace_trust: self
                .workspace_trust
                .map(|e| e.resolve(&defaults.workspace_trust))
                .unwrap_or_else(|| defaults.workspace_trust.clone()),
        };
        // Treat `0` as "not set" for numeric settings where a literal zero is
        // meaningless (wrap_column, page_width, tab_size).
        config.normalize_zero_sentinels();
        config
    }
}

// Default implementation for LanguageConfig to support merge_hashmap_recursive
impl Default for LanguageConfig {
    fn default() -> Self {
        Self {
            extensions: Vec::new(),
            filenames: Vec::new(),
            grammar: String::new(),
            comment_prefix: None,
            block_comment_start: None,
            block_comment_end: None,
            auto_indent: None,
            auto_close: None,
            auto_surround: None,
            textmate_grammar: None,
            show_whitespace_tabs: true,
            line_wrap: None,
            wrap_column: None,
            page_view: None,
            page_width: None,
            use_tabs: None,
            tab_size: None,
            formatter: None,
            format_on_save: false,
            on_save: Vec::new(),
            word_characters: None,
            indent: None,
            indentation_guide: None,
            edit_rules: Vec::new(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn merge_option_higher_precedence_wins() {
        let mut higher: Option<i32> = Some(10);
        let lower: Option<i32> = Some(5);
        higher.merge_from(&lower);
        assert_eq!(higher, Some(10));
    }

    #[test]
    fn merge_option_fills_from_lower_when_none() {
        let mut higher: Option<i32> = None;
        let lower: Option<i32> = Some(5);
        higher.merge_from(&lower);
        assert_eq!(higher, Some(5));
    }

    #[test]
    fn merge_editor_config_recursive() {
        let mut higher = PartialEditorConfig {
            tab_size: Some(2),
            ..Default::default()
        };
        let lower = PartialEditorConfig {
            tab_size: Some(4),
            line_numbers: Some(true),
            ..Default::default()
        };

        higher.merge_from(&lower);

        assert_eq!(higher.tab_size, Some(2)); // Higher wins
        assert_eq!(higher.line_numbers, Some(true)); // Filled from lower
    }

    /// Every layer reaches the config through `merge_from`, so a field it
    /// leaves out is dropped from the user's file on every load, silently.
    /// The higher layer is empty, then has every section, itself empty: only
    /// the first misses a map that is empty by default, and only the second
    /// runs a section's own `merge_from` (an absent one is cloned whole). A
    /// field whose default is unset, and not set here, goes unchecked.
    #[test]
    fn merge_into_an_empty_layer_keeps_every_field() {
        let mut config = crate::config::Config::default();
        config.locale = crate::config::LocaleName(Some("en".to_string()));
        config.default_language = Some("markdown".to_string());
        config.diagnostic_classes.insert(
            "Harper".to_string(),
            vec![crate::types::DiagnosticClass {
                codes: vec!["SpellCheck".to_string()],
                ..Default::default()
            }],
        );
        let lower = PartialConfig::from(&config);
        let lower_json = serde_json::to_value(&lower).unwrap();

        let sections: serde_json::Map<_, _> = lower_json
            .as_object()
            .unwrap()
            .iter()
            // `env` is replaced whole by a higher layer that has one.
            .filter(|(key, value)| value.is_object() && *key != "env")
            .map(|(key, _)| (key.clone(), serde_json::json!({})))
            .collect();
        for higher in [serde_json::json!({}), sections.into()] {
            let mut merged: PartialConfig = serde_json::from_value(higher).unwrap();
            merged.merge_from(&lower);
            assert_eq!(serde_json::to_value(&merged).unwrap(), lower_json);
        }
    }

    #[test]
    fn merge_partial_config_combines_languages() {
        let mut higher = PartialConfig {
            languages: Some(HashMap::from([(
                "rust".to_string(),
                PartialLanguageConfig {
                    tab_size: Some(4),
                    ..Default::default()
                },
            )])),
            ..Default::default()
        };
        let lower = PartialConfig {
            languages: Some(HashMap::from([(
                "python".to_string(),
                PartialLanguageConfig {
                    tab_size: Some(4),
                    ..Default::default()
                },
            )])),
            ..Default::default()
        };

        higher.merge_from(&lower);

        let langs = higher.languages.unwrap();
        assert!(langs.contains_key("rust"));
        assert!(langs.contains_key("python"));
    }

    #[test]
    fn merge_languages_same_key_higher_wins() {
        let mut higher = PartialConfig {
            languages: Some(HashMap::from([(
                "rust".to_string(),
                PartialLanguageConfig {
                    tab_size: Some(2),
                    use_tabs: Some(true),
                    ..Default::default()
                },
            )])),
            ..Default::default()
        };
        let lower = PartialConfig {
            languages: Some(HashMap::from([(
                "rust".to_string(),
                PartialLanguageConfig {
                    tab_size: Some(4),
                    auto_indent: Some(false),
                    ..Default::default()
                },
            )])),
            ..Default::default()
        };

        higher.merge_from(&lower);

        let langs = higher.languages.unwrap();
        let rust = langs.get("rust").unwrap();
        assert_eq!(rust.tab_size, Some(2)); // Higher wins
        assert_eq!(rust.use_tabs, Some(true)); // From higher
        assert_eq!(rust.auto_indent, Some(false)); // Filled from lower
    }

    #[test]
    fn resolve_fills_defaults() {
        let partial = PartialConfig {
            theme: Some(ThemeName::from("dark")),
            ..Default::default()
        };

        let resolved = partial.resolve();

        assert_eq!(resolved.theme.0, "dark");
        assert_eq!(resolved.editor.tab_size, 4); // Default
        assert!(resolved.editor.line_numbers); // Default true
    }

    #[test]
    fn resolve_preserves_set_values() {
        let partial = PartialConfig {
            editor: Some(PartialEditorConfig {
                tab_size: Some(2),
                line_numbers: Some(false),
                ..Default::default()
            }),
            ..Default::default()
        };

        let resolved = partial.resolve();

        assert_eq!(resolved.editor.tab_size, 2);
        assert!(!resolved.editor.line_numbers);
    }

    #[test]
    fn resolve_normalizes_indentation_guide_glyph() {
        let partial = PartialConfig {
            editor: Some(PartialEditorConfig {
                indentation_guide_glyph: Some("  ┊  ".to_string()),
                ..Default::default()
            }),
            ..Default::default()
        };

        let resolved = partial.resolve();
        assert_eq!(resolved.editor.indentation_guide_glyph, "┊");

        let partial = PartialConfig {
            editor: Some(PartialEditorConfig {
                indentation_guide_glyph: Some("   ".to_string()),
                ..Default::default()
            }),
            ..Default::default()
        };

        let resolved = partial.resolve();
        assert_eq!(resolved.editor.indentation_guide_glyph, "▏");
    }

    #[test]
    fn roundtrip_config_to_partial_and_back() {
        let original = crate::config::Config::default();
        let partial = PartialConfig::from(&original);
        let resolved = partial.resolve();

        assert_eq!(original.theme, resolved.theme);
        assert_eq!(original.editor.tab_size, resolved.editor.tab_size);
        assert_eq!(original.check_for_updates, resolved.check_for_updates);
    }

    // ============= Plugin Config Delta Saving Tests =============

    #[test]
    fn plugins_with_default_enabled_not_serialized() {
        // When all plugins have enabled=true (the default), plugins should be None
        let mut config = crate::config::Config::default();
        config.plugins.insert(
            "test_plugin".to_string(),
            PluginConfig {
                enabled: true, // Default value
                path: Some(std::path::PathBuf::from("/path/to/plugin.ts")),
                settings: serde_json::Value::Null,
            },
        );

        let partial = PartialConfig::from(&config);

        // plugins should be None since all have default values
        assert!(
            partial.plugins.is_none(),
            "Plugins with default enabled=true should not be serialized"
        );
    }

    #[test]
    fn plugins_with_disabled_are_serialized() {
        // When a plugin is disabled, it should be included in the partial config
        let mut config = crate::config::Config::default();
        config.plugins.insert(
            "enabled_plugin".to_string(),
            PluginConfig {
                enabled: true,
                path: Some(std::path::PathBuf::from("/path/to/enabled.ts")),
                settings: serde_json::Value::Null,
            },
        );
        config.plugins.insert(
            "disabled_plugin".to_string(),
            PluginConfig {
                enabled: false, // Not default!
                path: Some(std::path::PathBuf::from("/path/to/disabled.ts")),
                settings: serde_json::Value::Null,
            },
        );

        let partial = PartialConfig::from(&config);

        // plugins should contain only the disabled plugin
        assert!(partial.plugins.is_some());
        let plugins = partial.plugins.unwrap();
        assert_eq!(
            plugins.len(),
            1,
            "Only disabled plugins should be serialized"
        );
        assert!(plugins.contains_key("disabled_plugin"));
        assert!(!plugins.contains_key("enabled_plugin"));

        // Check the disabled plugin has correct values
        let disabled = plugins.get("disabled_plugin").unwrap();
        assert_eq!(disabled.enabled, Some(false));
        // Path should be None - it's auto-discovered and shouldn't be saved
        assert!(disabled.path.is_none(), "Path should not be serialized");
    }

    #[test]
    fn plugin_path_never_serialized() {
        // Even for disabled plugins, path should never be serialized
        let mut config = crate::config::Config::default();
        config.plugins.insert(
            "my_plugin".to_string(),
            PluginConfig {
                enabled: false,
                path: Some(std::path::PathBuf::from("/some/path/plugin.ts")),
                settings: serde_json::Value::Null,
            },
        );

        let partial = PartialConfig::from(&config);
        let plugins = partial.plugins.unwrap();
        let plugin = plugins.get("my_plugin").unwrap();

        assert!(
            plugin.path.is_none(),
            "Path is runtime-discovered and should never be serialized"
        );
    }

    #[test]
    fn resolving_partial_with_disabled_plugin_preserves_state() {
        // Loading a config with a disabled plugin should preserve disabled state
        let partial = PartialConfig {
            plugins: Some(HashMap::from([(
                "my_plugin".to_string(),
                PartialPluginConfig {
                    enabled: Some(false),
                    path: None,
                    settings: serde_json::Value::Null,
                },
            )])),
            ..Default::default()
        };

        let resolved = partial.resolve();

        // Plugin should exist and be disabled
        let plugin = resolved.plugins.get("my_plugin");
        assert!(
            plugin.is_some(),
            "Disabled plugin should be in resolved config"
        );
        assert!(
            !plugin.unwrap().enabled,
            "Plugin should remain disabled after resolve"
        );
    }

    #[test]
    fn merge_plugins_preserves_higher_precedence_disabled_state() {
        // When merging, higher precedence disabled state should win
        let mut higher = PartialConfig {
            plugins: Some(HashMap::from([(
                "my_plugin".to_string(),
                PartialPluginConfig {
                    enabled: Some(false), // User disabled
                    path: None,
                    settings: serde_json::Value::Null,
                },
            )])),
            ..Default::default()
        };

        let lower = PartialConfig {
            plugins: Some(HashMap::from([(
                "my_plugin".to_string(),
                PartialPluginConfig {
                    enabled: Some(true), // Lower layer has it enabled
                    path: None,
                    settings: serde_json::Value::Null,
                },
            )])),
            ..Default::default()
        };

        higher.merge_from(&lower);

        let plugins = higher.plugins.unwrap();
        let plugin = plugins.get("my_plugin").unwrap();
        assert_eq!(
            plugin.enabled,
            Some(false),
            "Higher precedence disabled state should win"
        );
    }

    #[test]
    fn roundtrip_disabled_plugin_only_saves_delta() {
        // Roundtrip test: create config with mix of enabled/disabled plugins,
        // convert to partial, serialize to JSON, deserialize, and verify
        let mut config = crate::config::Config::default();
        config.plugins.insert(
            "plugin_a".to_string(),
            PluginConfig {
                enabled: true,
                path: Some(std::path::PathBuf::from("/a.ts")),
                settings: serde_json::Value::Null,
            },
        );
        config.plugins.insert(
            "plugin_b".to_string(),
            PluginConfig {
                enabled: false,
                path: Some(std::path::PathBuf::from("/b.ts")),
                settings: serde_json::Value::Null,
            },
        );
        config.plugins.insert(
            "plugin_c".to_string(),
            PluginConfig {
                enabled: true,
                path: Some(std::path::PathBuf::from("/c.ts")),
                settings: serde_json::Value::Null,
            },
        );

        // Convert to partial (delta)
        let partial = PartialConfig::from(&config);

        // Serialize to JSON
        let json = serde_json::to_string(&partial).unwrap();

        // Verify only plugin_b is in the JSON
        assert!(
            json.contains("plugin_b"),
            "Disabled plugin should be in serialized JSON"
        );
        assert!(
            !json.contains("plugin_a"),
            "Enabled plugin_a should not be in serialized JSON"
        );
        assert!(
            !json.contains("plugin_c"),
            "Enabled plugin_c should not be in serialized JSON"
        );

        // Deserialize back
        let deserialized: PartialConfig = serde_json::from_str(&json).unwrap();

        // Verify plugins section only contains the disabled one
        let plugins = deserialized.plugins.unwrap();
        assert_eq!(plugins.len(), 1);
        assert!(plugins.contains_key("plugin_b"));
        assert_eq!(plugins.get("plugin_b").unwrap().enabled, Some(false));
    }
}
