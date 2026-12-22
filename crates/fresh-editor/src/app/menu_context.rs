//! Menu context computation.
//!
//! This module provides methods to compute menu context values that determine
//! when menu items and commands should be enabled or disabled. Each context
//! value has a dedicated method that encapsulates the logic for checking
//! whether that feature is available.

use super::Editor;
use crate::view::ui::context_keys;

impl Editor {
    /// Return a clone of the current menu context (boolean state flags).
    ///
    /// This is used by the GUI layer to sync native menu item states
    /// (enabled/disabled, checkmarks) without knowing about the editor's
    /// internal state.
    pub fn menu_context(&self) -> crate::view::ui::MenuContext {
        self.menu_state.context.clone()
    }

    /// Return the fully-expanded menu definitions (with `DynamicSubmenu`
    /// items resolved to `Submenu`).  Used by the GUI layer to build
    /// platform-native menus.
    ///
    /// Delegates to [`Self::all_menus_expanded`] so the native menus show
    /// exactly what the TUI menu bar and the web client's menus show — the
    /// user's configured menus plus every plugin contribution. Building
    /// from `MenuConfig::translated_menus()` instead would rebuild the
    /// *defaults*, silently dropping both.
    pub fn expanded_menu_definitions(&self) -> Vec<fresh_core::menu::Menu> {
        self.all_menus_expanded()
    }

    /// The exact menu list the shell describes: the configured menus
    /// (`self.menus`, dynamic submenus expanded — reusing the
    /// `expanded_menus_cache` when populated) followed by the plugin-contributed
    /// menus (also expanded). This is the single expansion path shared by the
    /// TUI renderer and the GUI's menus, so the two frontends
    /// never diverge on which menus/items exist.
    pub fn all_menus_expanded(&self) -> Vec<fresh_core::menu::Menu> {
        use crate::config::MenuExt;

        let themes_dir = self.menu_state.themes_dir.clone();
        // Config menus: reuse the renderer's cached expansion (avoids rescanning
        // theme JSON every frame); fall back to expanding `self.menus` directly.
        let mut all: Vec<fresh_core::menu::Menu> = match self.expanded_menus_cache.get() {
            Some(cached) => cached.menus.clone(),
            None => {
                let mut m = self.menus.clone();
                for menu in &mut m.menus {
                    menu.expand_dynamic_items(&themes_dir);
                }
                m.menus
            }
        };
        for plugin_menu in &self.menu_state.plugin_menus {
            let mut menu = plugin_menu.clone();
            menu.expand_dynamic_items(&themes_dir);
            all.push(menu);
        }
        all
    }

    /// Update all menu context values based on current editor state.
    /// This should be called before rendering the menu bar.
    pub fn update_menu_context(&mut self) {
        // One shared answer to "what can this buffer be asked to do", also used
        // by the command palette so the two surfaces can't drift.
        let caps = self.buffer_capabilities();
        // Window-scoped lookups delegated to `Window`. The View menu's Line
        // Numbers / Line Wrap toggles flip the global setting, so on a tab
        // that isn't a text buffer (terminal, Welcome, plugin panels) the
        // checkbox reports that setting: the tab's own view state there is
        // whatever the tab chose for itself, not something the toggle
        // controls (#3550).
        let (line_numbers, line_wrap) = if caps.is_text_buffer {
            (
                self.active_window().is_line_numbers_visible(),
                self.active_window().is_line_wrap_enabled(),
            )
        } else {
            (
                self.config.editor.line_numbers,
                self.config.editor.line_wrap,
            )
        };
        let page_view = self.active_window().is_page_view();
        let file_explorer_visible = self.file_explorer_visible();
        let file_explorer_focused = self.active_window().is_file_explorer_focused();
        // `Some` for a mounted dock whether it's focused or blurred — the
        // menu checkbox tracks visibility, not who owns the keyboard.
        let dock_visible = self.dock.is_some();
        let mouse_capture = self
            .mouse_capture
            .load(std::sync::atomic::Ordering::Relaxed);
        let mouse_hover = self.config.editor.mouse_hover_enabled;
        let inlay_hints = self.config.editor.enable_inlay_hints;
        let has_buffer = caps.has_buffer;
        let has_text_buffer = caps.is_text_buffer;
        let has_selection = has_buffer && self.has_active_selection();
        let can_copy = has_selection
            || file_explorer_focused
            || self
                .file_explorer()
                .as_ref()
                .map(|fe| fe.get_selected().is_some())
                .unwrap_or(false);
        // Cut mirrors Copy in the explorer (it cuts the selected *file*), but in
        // the editor it removes text, so it needs a buffer that accepts edits.
        let can_cut = if file_explorer_focused {
            can_copy
        } else {
            can_copy && caps.editable
        };
        // Paste is available in the explorer only when a file is in the clipboard,
        // or in the editor only when no file is in the clipboard — and only into
        // something that accepts edits. Pasting *into* a terminal is
        // `TerminalPaste`, a different action with its own binding.
        let can_paste = if file_explorer_focused {
            self.active_window().file_explorer_clipboard.is_some()
        } else {
            caps.editable && self.active_window().file_explorer_clipboard.is_none()
        };
        let menu_bar = self.active_window_mut().menu_bar_visible;
        let vertical_scrollbar = self.config.editor.show_vertical_scrollbar;
        let horizontal_scrollbar = self.config.editor.show_horizontal_scrollbar;

        // File explorer state
        let show_hidden = self.active_window().is_file_explorer_showing_hidden();
        let show_gitignored = self.active_window().is_file_explorer_showing_gitignored();

        // Language-dependent context values
        let lsp_available = self.active_window().is_lsp_available();
        let formatter_available = self.active_window().is_formatter_available();

        // Session mode (for detach command availability)
        let session_mode = self.session_mode;

        // Scroll sync state
        let scroll_sync = self.active_window().same_buffer_scroll_sync;
        let has_same_buffer_splits = self.active_window().has_same_buffer_splits();

        // Keybinding map state
        let active_keymap: &str = &self.config.active_keybinding_map;

        // Who reorders right-to-left text, as in effect (Bidi: Toggle
        // changes it for the session only).
        use crate::config::BidiReordering;
        let bidi_reordering = crate::services::terminal_modes::bidi_reordering();
        let paragraph_direction = self.paragraph_direction();
        use fresh_core::bidi::ParagraphMode;

        let plugin_contexts: Vec<String> = self
            .active_window()
            .active_custom_contexts
            .iter()
            .cloned()
            .collect();

        // Apply all context values
        self.menu_state
            .context
            .set(context_keys::HAS_BUFFER, has_buffer)
            .set(context_keys::HAS_TEXT_BUFFER, has_text_buffer)
            .set(context_keys::CAN_SAVE, caps.can_save())
            .set(context_keys::CAN_SAVE_ALL, caps.any_modified)
            .set(context_keys::CAN_REVERT, caps.can_revert())
            .set(context_keys::CAN_EDIT, caps.editable)
            .set(context_keys::KEYMAP_DEFAULT, active_keymap == "default")
            .set(context_keys::KEYMAP_EMACS, active_keymap == "emacs")
            .set(context_keys::KEYMAP_VSCODE, active_keymap == "vscode")
            .set(context_keys::KEYMAP_MACOS, active_keymap == "macos")
            .set(context_keys::KEYMAP_MACOS_GUI, active_keymap == "macos-gui")
            .set(
                context_keys::BIDI_REORDER_AUTO,
                bidi_reordering == BidiReordering::Auto,
            )
            .set(
                context_keys::BIDI_REORDER_EDITOR,
                bidi_reordering == BidiReordering::Editor,
            )
            .set(
                context_keys::BIDI_REORDER_TERMINAL,
                bidi_reordering == BidiReordering::Terminal,
            )
            .set(context_keys::BIDI_RTL_UI, fresh_core::bidi::ui_rtl())
            .set(
                context_keys::BIDI_CONTROL_MARKERS,
                fresh_core::bidi::show_controls(),
            )
            .set(
                context_keys::BIDI_PARAGRAPH_AUTO,
                paragraph_direction == ParagraphMode::Auto,
            )
            .set(
                context_keys::BIDI_PARAGRAPH_RTL,
                paragraph_direction == ParagraphMode::Rtl,
            )
            .set(
                context_keys::BIDI_PARAGRAPH_LTR,
                paragraph_direction == ParagraphMode::Ltr,
            )
            .set(context_keys::LINE_NUMBERS, line_numbers)
            .set(context_keys::LINE_WRAP, line_wrap)
            .set(context_keys::PAGE_VIEW, page_view)
            // Keep backward-compatible key for existing keybindings/menus
            .set(context_keys::COMPOSE_MODE, page_view)
            .set(context_keys::FILE_EXPLORER, file_explorer_visible)
            .set(context_keys::DOCK, dock_visible)
            .set(context_keys::FILE_EXPLORER_FOCUSED, file_explorer_focused)
            .set(context_keys::MOUSE_CAPTURE, mouse_capture)
            .set(context_keys::MOUSE_HOVER, mouse_hover)
            .set(context_keys::INLAY_HINTS, inlay_hints)
            .set(context_keys::LSP_AVAILABLE, lsp_available)
            .set(context_keys::FILE_EXPLORER_SHOW_HIDDEN, show_hidden)
            .set(context_keys::FILE_EXPLORER_SHOW_GITIGNORED, show_gitignored)
            .set(context_keys::HAS_SELECTION, has_selection)
            .set(context_keys::CAN_COPY, can_copy)
            .set(context_keys::CAN_CUT, can_cut)
            .set(context_keys::CAN_PASTE, can_paste)
            .set(context_keys::MENU_BAR, menu_bar)
            .set(context_keys::FORMATTER_AVAILABLE, formatter_available)
            .set(context_keys::SESSION_MODE, session_mode)
            .set(context_keys::VERTICAL_SCROLLBAR, vertical_scrollbar)
            .set(context_keys::HORIZONTAL_SCROLLBAR, horizontal_scrollbar)
            .set(context_keys::SCROLL_SYNC, scroll_sync)
            .set(context_keys::HAS_SAME_BUFFER_SPLITS, has_same_buffer_splits)
            // A plugin's rows (`editor.addMenuItem`) are gated and checked
            // by the contexts it sets, as its right-click rows are.
            .set_plugin_contexts(plugin_contexts);
    }
}

impl crate::app::window::Window {
    /// Check if line numbers are visible for the buffer the user is on.
    pub(crate) fn is_line_numbers_visible(&self) -> bool {
        self.focused_view().show_line_numbers
    }

    /// Check if line wrap is enabled for the buffer the user is on.
    pub(crate) fn is_line_wrap_enabled(&self) -> bool {
        self.focused_view().viewport.line_wrap_enabled
    }

    /// Check if compose mode is active in the current buffer.
    pub(crate) fn is_page_view(&self) -> bool {
        self.focused_view().view_mode == crate::state::ViewMode::PageView
    }

    /// Check if the file explorer is currently focused.
    pub(crate) fn is_file_explorer_focused(&self) -> bool {
        self.key_context == crate::input::keybindings::KeyContext::FileExplorer
    }

    /// Check if the file explorer is showing hidden files.
    pub(crate) fn is_file_explorer_showing_hidden(&self) -> bool {
        self.file_explorer
            .as_ref()
            .map(|fe| fe.ignore_patterns().show_hidden())
            .unwrap_or(false)
    }

    /// Check if the file explorer is showing gitignored files.
    pub(crate) fn is_file_explorer_showing_gitignored(&self) -> bool {
        self.file_explorer
            .as_ref()
            .map(|fe| fe.ignore_patterns().show_gitignored())
            .unwrap_or(false)
    }

    /// Check if an LSP server is available and ready for the current buffer's language.
    pub(crate) fn is_lsp_available(&self) -> bool {
        let buffer_id = self.active_buffer();

        // Check if LSP is enabled for this buffer
        if let Some(metadata) = self.buffer_metadata.get(&buffer_id) {
            if !metadata.lsp_enabled {
                return false;
            }
        } else {
            return false;
        }

        // Use buffer's stored language
        self.buffers
            .get(&buffer_id)
            .map(|state| self.lsp.is_server_ready(&state.language))
            .unwrap_or(false)
    }

    /// Check if the active buffer is shown in more than one visible split.
    ///
    /// Counted over the panes that show a buffer (`buffer_panes`): a pane
    /// showing a group tab does not show the buffer behind it.
    pub(crate) fn has_same_buffer_splits(&self) -> bool {
        let active = self.active_buffer();
        self.buffer_panes()
            .into_iter()
            .filter(|(_, b)| *b == active)
            .count()
            > 1
    }

    /// Check if a formatter is configured for the current buffer's language.
    pub(crate) fn is_formatter_available(&self) -> bool {
        let buffer_id = self.active_buffer();
        self.buffers
            .get(&buffer_id)
            .and_then(|state| {
                self.config()
                    .languages
                    .get(&state.language)
                    .and_then(|lc| lc.formatter.as_ref())
                    .map(|_| true)
            })
            .unwrap_or(false)
    }
}
