//! Input handling for the file open dialog
//!
//! This module handles keyboard and mouse input specifically for the file
//! browser popup when the Open File or Switch Project prompt is active.

use super::file_open::{Browse, BrowseMode, FileOpenState, SortMode, Toggle};
use super::Editor;
use crate::input::keybindings::Action;
use crate::view::prompt::PromptType;
use fresh_i18n::t;

impl Editor {
    /// Check if the file open dialog is active (for OpenFile, SwitchProject, or SaveFileAs)
    pub fn is_file_open_active(&self) -> bool {
        self.active_window()
            .prompt
            .as_ref()
            .map(|p| {
                matches!(
                    p.prompt_type,
                    PromptType::OpenFile | PromptType::SwitchProject | PromptType::SaveFileAs
                )
            })
            .unwrap_or(false)
            && self.active_window().file_open_state.is_some()
    }

    /// Check if we're in folder-only selection mode (Switch Project)
    fn is_folder_open_mode(&self) -> bool {
        self.active_window()
            .prompt
            .as_ref()
            .map(|p| p.prompt_type == PromptType::SwitchProject)
            .unwrap_or(false)
    }

    /// Check if we're in save mode (Save As)
    fn is_save_mode(&self) -> bool {
        self.active_window()
            .prompt
            .as_ref()
            .map(|p| p.prompt_type == PromptType::SaveFileAs)
            .unwrap_or(false)
    }

    /// What confirming in the open browser chooses: by its prompt, and a
    /// plugin's pick waiting on it.
    fn file_open_mode(&self) -> BrowseMode {
        if self.is_folder_open_mode() {
            BrowseMode::Folder
        } else if self.is_save_mode() {
            BrowseMode::Save
        } else if self.active_window().pending_file_pick_callback.is_some() {
            BrowseMode::Pick
        } else {
            BrowseMode::Open
        }
    }

    /// Take one step of the browser's own behaviour (`app::file_open`) over
    /// its state and the prompt's text, then do what it leaves to the
    /// editor. `None` when there is no browser, or the step is not its.
    fn file_open_step(
        &mut self,
        step: impl FnOnce(&mut FileOpenState, &mut String, BrowseMode) -> Option<Browse>,
    ) -> Option<()> {
        let mode = self.file_open_mode();
        let before = self
            .active_window()
            .prompt
            .as_ref()
            .map(|p| p.input_str().to_string())
            .unwrap_or_default();
        let mut input = before.clone();
        let state = self.active_window_mut().file_open_state.as_mut()?;
        let browse = step(state, &mut input, mode)?;
        if input != before {
            if let Some(prompt) = self.active_window_mut().prompt.as_mut() {
                prompt.set_input_plain(input);
            }
        }
        self.file_open_follow(browse);
        Some(())
    }

    /// Do what a step of the browser left to the editor.
    fn file_open_follow(&mut self, browse: Browse) {
        match browse {
            Browse::Stay => {}
            Browse::List(dir) => self.list_file_open_directory(dir),
            Browse::File { path, line, column } => {
                self.file_open_open_file_at_location(path, line, column)
            }
            Browse::Create(path) => self.file_open_create_new_file(path),
            Browse::Save(path) => self.file_open_save_file(path),
            Browse::SaveWithoutName => {
                self.set_status_message(t!("file.save_as_no_filename").to_string())
            }
            Browse::Folder(path) => self.file_open_select_folder(path),
            Browse::Cancel => {
                self.cancel_prompt();
                self.active_window_mut().file_open_state = None;
            }
        }
    }

    /// Handle action for file open dialog
    /// Returns true if the action was handled, false if it should be passed to normal prompt handling
    pub fn handle_file_open_action(&mut self, action: &Action) -> bool {
        if !self.is_file_open_active() {
            return false;
        }
        match action {
            Action::FileBrowserToggleHidden => {
                self.file_open_toggle_hidden();
                true
            }
            Action::FileBrowserToggleDetectEncoding => {
                self.file_open_toggle_detect_encoding();
                true
            }
            // The rest is the browser's (`FileOpenState::on_action`); text
            // input is the prompt's, which updates the filter.
            _ => self
                .file_open_step(|state, input, mode| state.on_action(action, input, mode))
                .is_some(),
        }
    }

    /// Select a folder as the new project root (for SwitchProject mode)
    fn file_open_select_folder(&mut self, path: std::path::PathBuf) {
        // Close the file browser
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();

        // Change the working directory
        self.change_working_dir(path);
    }

    /// Open a file from the file browser and optionally jump to line/column
    /// When the browser was opened by `editor.pickFile`, a confirmed
    /// path is *delivered*, not opened: tear down the browser, resolve
    /// the plugin's promise with the absolute path, and report handled.
    fn resolve_pending_file_pick(&mut self, path: &std::path::Path) -> bool {
        let Some(callback_id) = self.active_window_mut().pending_file_pick_callback.take() else {
            return false;
        };
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        let json = serde_json::to_string(&path.display().to_string())
            .unwrap_or_else(|_| "null".to_string());
        self.plugin_manager
            .read()
            .unwrap()
            .resolve_callback(callback_id, json);
        true
    }

    fn file_open_open_file_at_location(
        &mut self,
        path: std::path::PathBuf,
        line: Option<usize>,
        column: Option<usize>,
    ) {
        if self.resolve_pending_file_pick(&path) {
            return;
        }
        // Check if encoding detection is disabled - if so, prompt for encoding first
        let detect_encoding = self
            .active_window_mut()
            .file_open_state
            .as_ref()
            .map(|s| s.detect_encoding)
            .unwrap_or(true);

        // Close the file browser
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();

        if !detect_encoding {
            // Start encoding selection prompt, then open with selected encoding
            self.start_open_file_with_encoding_prompt(path);
            return;
        }

        // Reset key context to Normal so editor gets focus
        // This is important when the file explorer was focused before opening the file browser
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;

        // Open the file with auto-detected encoding
        tracing::info!("[SYNTAX DEBUG] file_open_dialog opening file: {:?}", path);
        if let Err(e) = self.open_file(&path) {
            // Check if this is a large file encoding confirmation error
            if let Some(confirmation) =
                e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
            {
                // Show confirmation prompt for large file with non-resynchronizable encoding
                let confirm = crate::app::confirm_dialog::large_file_encoding(
                    confirmation.encoding.display_name(),
                    confirmation.file_size,
                    &confirmation.path,
                );
                self.start_confirm_prompt(
                    confirm.body.clone(),
                    PromptType::ConfirmLargeFileEncoding {
                        path: confirmation.path.clone(),
                    },
                    confirm,
                );
            } else {
                self.set_status_message(
                    t!("file.error_opening", error = e.to_string()).to_string(),
                );
            }
        } else {
            if let Some(line) = line {
                self.goto_line_col(line, column);
            }
            self.set_status_message(
                t!("file.opened", path = path.display().to_string()).to_string(),
            );
        }
    }

    /// Start the large file encoding confirmation prompt.
    ///
    /// This is called when opening a file that has a non-resynchronizable encoding
    /// (like GBK, GB18030, Shift-JIS) and the file is large enough to require
    /// user confirmation before loading the entire file into memory.
    pub fn start_large_file_encoding_confirmation(
        &mut self,
        confirmation: &crate::model::buffer::LargeFileEncodingConfirmation,
    ) {
        let confirm = crate::app::confirm_dialog::large_file_encoding(
            confirmation.encoding.display_name(),
            confirmation.file_size,
            &confirmation.path,
        );
        self.start_confirm_prompt(
            confirm.body.clone(),
            PromptType::ConfirmLargeFileEncoding {
                path: confirmation.path.clone(),
            },
            confirm,
        );
    }

    /// Start the encoding selection prompt for opening a file
    pub fn start_open_file_with_encoding_prompt(&mut self, path: std::path::PathBuf) {
        use crate::model::buffer::Encoding;
        use crate::view::prompt::PromptType;

        // Default to UTF-8 as the suggested encoding
        let suggestions: Vec<crate::input::commands::Suggestion> = Encoding::all()
            .iter()
            .map(|enc| {
                let is_default = *enc == Encoding::Utf8;
                crate::input::commands::Suggestion {
                    id: enc.display_name().to_string(),
                    description_spans: None,
                    text: format!("{} ({})", enc.display_name(), enc.description()),
                    description: if is_default {
                        Some("default".to_string())
                    } else {
                        None
                    },
                    value: Some(enc.display_name().to_string()),
                    disabled: false,
                    keybinding: None,
                    source: None,
                }
            })
            .collect();

        self.set_prompt(crate::view::prompt::Prompt::with_suggestions(
            t!("prompt.label.select_encoding").to_string(),
            PromptType::OpenFileWithEncoding { path },
            suggestions,
        ));

        // Pre-select UTF-8
        if let Some(prompt) = self.active_window_mut().prompt.as_mut() {
            if !prompt.suggestions.is_empty() {
                prompt.select_suggestion(Some(0)); // UTF-8 is first
                let enc = Encoding::Utf8;
                prompt.set_input_plain(format!("{} ({})", enc.display_name(), enc.description()));
            }
        }
    }

    /// Create a new file (opens an unsaved buffer that will create the file on save)
    fn file_open_create_new_file(&mut self, path: std::path::PathBuf) {
        // Unreachable in pick mode: `file_open_confirm` rejects a typed
        // path that names nothing on disk before it gets here, so a pick
        // never resolves with a file that does not exist.
        // Close the file browser
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();

        // Reset key context to Normal so editor gets focus
        // This is important when the file explorer was focused before opening the file browser
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;

        // Open the file - this will create an unsaved buffer with the path set
        if let Err(e) = self.open_file(&path) {
            self.set_status_message(t!("file.error_opening", error = e.to_string()).to_string());
        } else {
            self.set_status_message(
                t!("file.created_new", path = path.display().to_string()).to_string(),
            );
        }
    }

    /// Save the current buffer to a file (for SaveFileAs mode)
    fn file_open_save_file(&mut self, path: std::path::PathBuf) {
        // Close the file browser
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();

        self.save_file_as_with_checks(path);
    }

    /// Update filter when prompt text changes
    pub fn update_file_open_filter(&mut self) {
        if !self.is_file_open_active() {
            return;
        }
        self.file_open_step(|state, input, _| Some(state.filter_typed(input)));
    }

    /// Handle sorting toggle (called from keybinding)
    pub fn file_open_toggle_sort(&mut self, mode: SortMode) {
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.set_sort_mode(mode);
        }
    }

    /// Handle hidden files toggle
    pub fn file_open_toggle_hidden(&mut self) {
        let shown = self.file_open_step(|state, _, _| Some(state.toggle(Toggle::ShowHidden)));
        let show_hidden = self
            .active_window()
            .file_open_state
            .as_ref()
            .is_some_and(|s| s.show_hidden);
        if shown.is_some() {
            let msg = if show_hidden {
                "Showing hidden files"
            } else {
                "Hiding hidden files"
            };
            self.set_status_message(msg.to_string());
        }
    }

    /// Handle encoding detection toggle
    pub fn file_open_toggle_detect_encoding(&mut self) {
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.toggle_detect_encoding();
            let new_state = state.detect_encoding;

            // Show status message
            let msg = if new_state {
                "Encoding auto-detection enabled"
            } else {
                "Encoding auto-detection disabled - will prompt for encoding"
            };
            self.set_status_message(msg.to_string());
        }
    }

    /// A navigation shortcut was pressed: the keyboard's section follows the
    /// press, and the browser goes where the shortcut points.
    pub fn file_open_press_shortcut(&mut self, index: usize) {
        self.file_open_step(|state, input, _| Some(state.press_shortcut(index, input)));
    }

    /// An entry row was clicked: it is the selection, and its name is the
    /// prompt's text.
    pub fn file_open_select_entry(&mut self, index: usize) {
        self.file_open_step(|state, input, _| {
            state.select_entry(index, input);
            Some(Browse::Stay)
        });
    }

    /// An entry row was double-clicked: open it (see
    /// `FileOpenState::activate_entry`).
    pub fn file_open_activate_entry(&mut self, index: usize) {
        if !self.is_file_open_active() {
            return;
        }
        self.file_open_step(|state, input, mode| Some(state.activate_entry(index, input, mode)));
    }
}
