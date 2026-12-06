//! Input handling for the file open dialog
//!
//! This module handles keyboard and mouse input specifically for the file
//! browser popup when the Open File or Switch Project prompt is active.

use super::file_open::{FileOpenSection, SortMode};
use super::prompt_actions::parse_path_line_col;
use super::Editor;
use crate::input::keybindings::Action;
use crate::view::prompt::PromptType;
use fresh_editor_core::model::host_path::AsHostPath;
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

    /// Handle action for file open dialog
    /// Returns true if the action was handled, false if it should be passed to normal prompt handling
    pub fn handle_file_open_action(&mut self, action: &Action) -> bool {
        if !self.is_file_open_active() {
            return false;
        }

        match action {
            // Navigation actions - Up/Down in file list
            Action::PromptSelectPrev => {
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.select_prev();
                }
                true
            }
            Action::PromptSelectNext => {
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.select_next();
                }
                true
            }
            Action::PromptPageUp => {
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.page_up();
                }
                true
            }
            Action::PromptPageDown => {
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.page_down();
                }
                true
            }
            // Let Home/End pass through to normal prompt cursor handling
            // PromptMoveStart and PromptMoveEnd are NOT intercepted here

            // Enter to confirm selection
            Action::PromptConfirm => {
                self.file_open_confirm();
                true
            }

            // Tab to autocomplete to selected item (and navigate into dir if it's a directory)
            Action::PromptAcceptSuggestion => {
                // Get the selected entry info
                let selected_info =
                    self.active_window_mut()
                        .file_open_state
                        .as_ref()
                        .and_then(|s| {
                            s.selected_index()
                                .and_then(|idx| s.entries.get(idx))
                                .map(|e| {
                                    (
                                        e.fs_entry.name.clone(),
                                        e.fs_entry.is_dir(),
                                        e.fs_entry.path.clone(),
                                    )
                                })
                        });

                if let Some((name, is_dir, path)) = selected_info {
                    if is_dir {
                        // Navigate into the directory
                        self.file_open_navigate_to((path).into_path_buf());
                    } else {
                        // Just autocomplete the filename
                        if let Some(prompt) = &mut self.active_window_mut().prompt {
                            prompt.set_input_plain(name);
                        }
                        // Update the filter to match
                        self.update_file_open_filter();
                    }
                }
                true
            }

            // Backspace when filter is empty goes to parent
            Action::PromptBackspace => {
                let filter_empty = self
                    .active_window_mut()
                    .file_open_state
                    .as_ref()
                    .map(|s| s.filter.is_empty())
                    .unwrap_or(true);
                let prompt_empty = self
                    .active_window()
                    .prompt
                    .as_ref()
                    .map(|p| p.input_str().is_empty())
                    .unwrap_or(true);

                if filter_empty && prompt_empty {
                    self.file_open_go_parent();
                    true
                } else {
                    // Let normal prompt handling delete the character
                    false
                }
            }

            // Escape cancels
            Action::PromptCancel => {
                self.cancel_prompt();
                self.active_window_mut().file_open_state = None;
                true
            }

            // Toggle hidden files visibility
            Action::FileBrowserToggleHidden => {
                self.file_open_toggle_hidden();
                true
            }

            // Toggle encoding detection
            Action::FileBrowserToggleDetectEncoding => {
                self.file_open_toggle_detect_encoding();
                true
            }

            // Text input is handled by normal prompt, but we need to update filter
            _ => false,
        }
    }

    /// Confirm selection in file open dialog
    fn file_open_confirm(&mut self) {
        let is_folder_mode = self.is_folder_open_mode();
        let is_save_mode = self.is_save_mode();
        let prompt_input = self
            .active_window()
            .prompt
            .as_ref()
            .map(|p| p.input_str().to_string())
            .unwrap_or_default();
        let (path_input, line, column) = parse_path_line_col(&prompt_input);

        // Get the current directory from file open state
        let current_dir = self
            .active_window_mut()
            .file_open_state
            .as_ref()
            .map(|s| s.current_dir.clone())
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_default());

        // If there's any prompt input, try to resolve it as a path
        if !path_input.is_empty() {
            // Resolved by the filesystem being browsed, which need not be the
            // client's: it knows where `~` is, whether the typed path is
            // already rooted, and which separator to join with.
            let expanded_path = self
                .authority()
                .filesystem
                .resolve_typed_path(current_dir.as_host(), &path_input)
                .into_path_buf();

            // A prefix of the highlighted directory (typically a partial dotfile
            // name) is a filter, not a new filename
            let names_new_file = Self::should_create_new_file(&path_input)
                && !self.file_open_highlighted_dir_extends(&path_input);

            // Both asked of that filesystem too, and read before the `&mut
            // self` calls below. `Path::is_dir` / `Path::is_file` stat the
            // client, so a remote directory was taken for a new file name —
            // and a path the client happens to have was browsed into while
            // the host had nothing there.
            let (is_dir, is_file) = {
                let fs = &self.authority().filesystem;
                (
                    fs.is_dir(expanded_path.as_host()).unwrap_or(false),
                    fs.is_file(expanded_path.as_host()).unwrap_or(false),
                )
            };

            if is_dir {
                if is_folder_mode {
                    // In folder mode, selecting a directory switches to it as the project root
                    self.file_open_select_folder(expanded_path);
                } else {
                    self.file_open_navigate_to(expanded_path);
                }
                return;
            } else if is_save_mode {
                // In save mode, save to the specified path
                self.file_open_save_file(expanded_path);
                return;
            } else if is_file && !is_folder_mode {
                // File exists - open it directly (handles pasted paths before async load completes)
                // Only allowed in file mode, not folder mode
                self.file_open_open_file_at_location(expanded_path, line, column);
                return;
            } else if !is_folder_mode
                && self.active_window().pending_file_pick_callback.is_some()
                && names_new_file
            {
                // Pick mode (`editor.pickFile`): the typed path names nothing
                // on disk, and a pick has nothing to create — resolving with a
                // path that does not exist only moves the failure into the
                // plugin, after the browser is already gone. Reject the
                // confirm silently: the browser stays open with the input
                // intact, and the user fixes the name or Escapes out.
                return;
            } else if !is_folder_mode && names_new_file {
                // File doesn't exist but input looks like a filename - create new file
                // This handles cases like "newfile.txt" or "/path/to/newfile.txt"
                self.file_open_create_new_file(expanded_path);
                return;
            }
            // File doesn't exist and doesn't look like a new filename -
            // fall through to use selected entry from file list
            // This allows partial filters like "bar" to match "bar.txt"
        }

        // Use the selected entry from the file list
        let (path, is_dir) = {
            let state = match &self.active_window_mut().file_open_state {
                Some(s) => s,
                None => {
                    // If no file is selected but we're in folder mode, use the current directory
                    if is_folder_mode {
                        self.file_open_select_folder(current_dir);
                    }
                    return;
                }
            };

            let path = match state.get_selected_path() {
                Some(p) => p,
                None => {
                    // In save mode with no input, we can't save
                    if is_save_mode {
                        self.set_status_message(t!("file.save_as_no_filename").to_string());
                        return;
                    }
                    // If no file is selected but we're in folder mode, use the current directory
                    if is_folder_mode {
                        self.file_open_select_folder(current_dir);
                    }
                    return;
                }
            };

            (path, state.selected_is_dir())
        };

        if is_dir {
            if is_folder_mode {
                // In folder mode, selecting a directory switches to it as the project root
                self.file_open_select_folder(path);
            } else {
                // Navigate into directory
                self.file_open_navigate_to(path);
            }
        } else if is_save_mode {
            // In save mode, save to the selected file
            self.file_open_save_file(path);
        } else if !is_folder_mode {
            // Open the file (only in file mode)
            self.file_open_open_file(path);
        }
        // In folder mode, selecting a file does nothing
    }

    /// Select a folder as the new project root (for SwitchProject mode)
    fn file_open_select_folder(&mut self, path: std::path::PathBuf) {
        // Close the file browser
        self.active_window_mut().file_open_state = None;
        self.drop_prompt();

        // Change the working directory
        self.change_working_dir(path);
    }

    /// Navigate to a directory in the file browser
    fn file_open_navigate_to(&mut self, path: std::path::PathBuf) {
        // Clear prompt input
        if let Some(prompt) = self.active_window_mut().prompt.as_mut() {
            prompt.set_input_plain(String::new());
        }
        // And the filter it drove: the new listing is built against the
        // state's filter, and an empty prompt re-applies nothing on load, so
        // a leftover filter would keep dimming non-matches and revealing
        // dotfiles it prefixes (issue #3874).
        if let Some(state) = self.active_window_mut().file_open_state.as_mut() {
            state.filter.clear();
        }

        // Load the new directory
        self.load_file_open_directory(path);
    }

    /// Open a file from the file browser
    fn file_open_open_file(&mut self, path: std::path::PathBuf) {
        self.file_open_open_file_at_location(path, None, None);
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
            "Select encoding: ".to_string(),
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

    /// Check if the input looks like a filename that should be created
    /// (has an extension or contains a path separator)
    fn should_create_new_file(input: &str) -> bool {
        // If input contains a dot with something after it (extension), or
        // contains a path separator, treat it as a file to be created
        let has_extension = input.rfind('.').is_some_and(|pos| {
            // Check there's something after the dot that's not a path separator
            let after_dot = &input[pos + 1..];
            !after_dot.is_empty() && !after_dot.contains('/') && !after_dot.contains('\\')
        });

        let has_path_separator = input.contains('/') || input.contains('\\');

        has_extension || has_path_separator
    }

    /// Check if the highlighted entry is a directory whose name starts with
    /// `input` (case-insensitively, like the filter)
    fn file_open_highlighted_dir_extends(&self, input: &str) -> bool {
        self.active_window()
            .file_open_state
            .as_ref()
            .and_then(|s| s.selected_entry())
            .is_some_and(|e| {
                e.fs_entry.is_dir()
                    && e.fs_entry
                        .name
                        .to_lowercase()
                        .starts_with(&input.to_lowercase())
            })
    }

    /// Navigate to parent directory
    fn file_open_go_parent(&mut self) {
        let parent = self
            .active_window_mut()
            .file_open_state
            .as_ref()
            .and_then(|s| s.current_dir.parent())
            .map(|p| p.to_path_buf());

        if let Some(parent_path) = parent {
            self.file_open_navigate_to(parent_path);
        }
    }

    /// Update filter when prompt text changes
    pub fn update_file_open_filter(&mut self) {
        if !self.is_file_open_active() {
            return;
        }

        let filter = self
            .active_window()
            .prompt
            .as_ref()
            .map(|p| p.input_str().to_string())
            .unwrap_or_default();

        // Check if user typed/pasted a path containing directory separators
        // Navigate to the parent directory of the path (so the file appears in the list)
        //
        // What separates is the browsed filesystem's business. On a POSIX
        // host a `\` is an ordinary character in a name, so only `/` counts;
        // on a Windows host both do.
        let style = self.authority().filesystem.style();
        let is_separator = |c: char| c.is_ascii() && style.is_separator(c as u8);
        if filter.contains(is_separator) {
            let current_dir = self
                .active_window_mut()
                .file_open_state
                .as_ref()
                .map(|s| s.current_dir.clone())
                .unwrap_or_else(|| std::env::current_dir().unwrap_or_default());

            // Resolved by the filesystem being browsed: `~`, rooted-ness and
            // the join all belong to it, not to the client.
            let full_path = self
                .authority()
                .filesystem
                .resolve_typed_path(current_dir.as_host(), &filter)
                .into_path_buf();

            // Get the parent directory and filename, split under the same
            // rules — `Path::parent` splits a remote path on the client's
            // separator, which is the wrong place or no place at all.
            let (target_dir, filename) = if filter.ends_with(is_separator) {
                // Path ends with a separator, treat the whole thing as a directory
                (full_path.clone(), String::new())
            } else {
                let at = self.authority().filesystem.at(full_path.as_host());
                let parent = at
                    .parent()
                    .map(|p| p.to_host_path_buf().into_path_buf())
                    .unwrap_or_else(|| full_path.clone());
                let name = at
                    .file_name()
                    .map(|n| n.to_string_lossy().to_string())
                    .unwrap_or_default();
                (parent, name)
            };

            // Navigate to target directory if it exists and is different from
            // current — existence asked of the filesystem being browsed.
            let target_is_dir = self
                .authority()
                .filesystem
                .is_dir(target_dir.as_host())
                .unwrap_or(false);
            if target_is_dir && target_dir != current_dir {
                // Update prompt to only show the filename (directory is shown separately)
                if let Some(prompt) = &mut self.active_window_mut().prompt {
                    prompt.set_input_plain(filename.clone());
                }
                self.load_file_open_directory(target_dir);

                // Apply filter with the filename only
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.apply_filter(&filename);
                }
                return;
            }
        }

        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.apply_filter(&filter);
        }
    }

    /// Handle sorting toggle (called from keybinding)
    pub fn file_open_toggle_sort(&mut self, mode: SortMode) {
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.set_sort_mode(mode);
        }
    }

    /// Handle hidden files toggle
    pub fn file_open_toggle_hidden(&mut self) {
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            let show_hidden = state.show_hidden;
            state.show_hidden = !show_hidden;
            let new_state = state.show_hidden;

            // Reload directory to apply change
            let current_dir = state.current_dir.clone();
            self.load_file_open_directory(current_dir);

            // Show status message
            let msg = if new_state {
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
        let target = self
            .active_window()
            .file_open_state
            .as_ref()
            .and_then(|s| s.shortcuts.get(index))
            .map(|sc| sc.path.clone());
        let Some(path) = target else {
            return;
        };
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.active_section = FileOpenSection::Navigation;
            state.selected_shortcut = index;
        }
        self.file_open_navigate_to(path);
    }

    /// An entry row was clicked: it is the selection, and its name is the
    /// prompt's text.
    pub fn file_open_select_entry(&mut self, index: usize) {
        let name = self
            .active_window()
            .file_open_state
            .as_ref()
            .and_then(|s| s.entries.get(index))
            .map(|e| e.fs_entry.name.clone());
        let Some(name) = name else {
            return;
        };
        if let Some(state) = &mut self.active_window_mut().file_open_state {
            state.active_section = FileOpenSection::Files;
            state.select_index(Some(index));
        }
        if let Some(prompt) = &mut self.active_window_mut().prompt {
            prompt.set_input_plain(name);
        }
    }

    /// An entry row was double-clicked: open it.
    ///
    /// In Switch Project (folder-only) mode, double-clicking a directory entry
    /// navigates INTO it like a file manager would, rather than immediately
    /// selecting it as the new project root. Selecting a project root remains
    /// available via Enter (or by typing a path) so keyboard users keep
    /// one-keypress confirmation.
    pub fn file_open_activate_entry(&mut self, index: usize) {
        if !self.is_file_open_active() {
            return;
        }
        self.file_open_select_entry(index);
        if self.is_folder_open_mode() {
            let dir = self
                .active_window()
                .file_open_state
                .as_ref()
                .and_then(|s| s.entries.get(index))
                .filter(|e| e.fs_entry.is_dir())
                .map(|e| e.fs_entry.path.clone());
            if let Some(path) = dir {
                self.file_open_navigate_to((path).into_path_buf());
                return;
            }
        }
        self.file_open_confirm();
    }
}
