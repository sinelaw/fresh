//! Prompt confirmation action handlers.
//!
//! This module contains handlers for different prompt types when the user confirms input.

use fresh_editor_core::model::host_path::AsHostPath;
use fresh_i18n::t;

use super::file_operations::SaveProgress;
use super::resolve_prompt_path;
use super::BufferId;
use super::BufferMetadata;
use super::Editor;
use crate::config_io::{ConfigLayer, ConfigResolver};
use crate::input::keybindings::Action;
use crate::services::plugins::hooks::HookArgs;
use crate::view::confirm::{Choice, Confirm, Tone};
use crate::view::prompt::PromptType;

/// Result of handling a prompt confirmation.
pub enum PromptResult {
    /// Prompt handled, continue normally
    Done,
    /// Prompt handled, should execute this action next
    ExecuteAction(Action),
    /// Prompt handled, should return early from handle_action
    EarlyReturn,
}

pub(super) fn parse_path_line_col(input: &str) -> (String, Option<usize>, Option<usize>) {
    crate::input::quick_open::parse_path_line_col(input)
}

/// Convert a parsed goto-line target into a concrete 1-based line number,
/// clamped into `1..=max_line`. Relative offsets are applied to `current_line`
/// with saturating arithmetic so users can't underflow past line 1.
pub(super) fn resolve_goto_line_target(
    target: crate::input::quick_open::GotoLineTarget,
    current_line: usize,
    max_line: usize,
) -> usize {
    use crate::input::quick_open::GotoLineTarget;
    let raw = match target {
        GotoLineTarget::Absolute(n) => n,
        GotoLineTarget::Relative(delta) => {
            if delta >= 0 {
                current_line.saturating_add(delta as usize)
            } else {
                current_line.saturating_sub(delta.unsigned_abs())
            }
        }
    };
    raw.clamp(1, max_line.max(1))
}

impl Editor {
    /// Handle prompt confirmation based on the prompt type.
    ///
    /// Returns a `PromptResult` indicating what the caller should do next.
    pub fn handle_prompt_confirm_input(
        &mut self,
        input: String,
        prompt_type: PromptType,
        selected_index: Option<usize>,
    ) -> PromptResult {
        match prompt_type {
            PromptType::OpenFile => {
                let (path_str, line, column) = parse_path_line_col(&input);
                let resolved_path = resolve_prompt_path(
                    &*self.authority().filesystem,
                    self.working_dir(),
                    &path_str,
                );

                self.open_file_with_jump(resolved_path, line, column);
            }
            PromptType::OpenFileWithEncoding { path } => {
                self.handle_open_file_with_encoding(&path, &input);
            }
            PromptType::ReloadWithEncoding => {
                self.handle_reload_with_encoding(&input);
            }
            PromptType::SwitchProject => {
                let resolved_path =
                    resolve_prompt_path(&*self.authority().filesystem, self.working_dir(), &input);

                // Asked of the filesystem the project would be opened on.
                // `Path::is_dir` stats the client, so a remote directory
                // that the client happens not to have was rejected as "not a
                // directory" — and one the client *does* have at the same
                // path was accepted for the wrong reason.
                let is_dir = self
                    .authority()
                    .filesystem
                    .is_dir(resolved_path.as_host())
                    .unwrap_or(false);
                if is_dir {
                    self.change_working_dir(resolved_path);
                } else {
                    self.set_status_message(
                        t!(
                            "file.not_directory",
                            path = resolved_path.display().to_string()
                        )
                        .to_string(),
                    );
                }
            }
            PromptType::SaveFileAs => {
                self.handle_save_file_as(&input);
            }
            PromptType::Search => {
                self.perform_search(&input);
            }
            PromptType::ReplaceSearch => {
                self.search_keeping_scope(&input);
                self.start_prompt(
                    t!("replace.prompt", search = &input).to_string(),
                    PromptType::Replace {
                        search: input.clone(),
                    },
                );
            }
            PromptType::Replace { search } => {
                if self.active_window().search_confirm_each {
                    self.start_interactive_replace(&search, &input);
                } else {
                    self.perform_replace(&search, &input);
                }
            }
            PromptType::QueryReplaceSearch => {
                self.search_keeping_scope(&input);
                self.start_prompt(
                    t!("replace.query_prompt", search = &input).to_string(),
                    PromptType::QueryReplace {
                        search: input.clone(),
                    },
                );
            }
            PromptType::QueryReplace { search } => {
                if self.active_window().search_confirm_each {
                    self.start_interactive_replace(&search, &input);
                } else {
                    self.perform_replace(&search, &input);
                }
            }
            PromptType::GotoLine => {
                let origin = self.take_goto_line_origin();
                let buffer_id = self.active_buffer();
                let current_line_1based = self
                    .active_window()
                    .primary_cursor_line(self.effective_active_split(), buffer_id)
                    + 1;
                if let Some(state) = self
                    .windows
                    .get(&self.active_window)
                    .map(|w| &w.buffers)
                    .expect("active window present")
                    .get(&buffer_id)
                {
                    let max_line = state.buffer.line_count().unwrap_or(1);
                    match crate::input::quick_open::parse_goto_line_input(&input) {
                        Some(target) => {
                            let line =
                                resolve_goto_line_target(target, current_line_1based, max_line);
                            self.goto_line_col(line, None);
                            self.record_goto_line_jump(buffer_id, origin);
                            self.set_status_message(t!("goto.jumped", line = line).to_string());
                        }
                        None => {
                            self.set_status_message(
                                t!("error.invalid_line", input = input.trim()).to_string(),
                            );
                        }
                    }
                } else {
                    self.set_status_message(t!("status.no_selection").to_string());
                }
            }
            PromptType::GotoByteOffset => {
                // Parse byte offset — strip optional trailing 'B' or 'b' suffix
                let trimmed = input.trim();
                let num_str = trimmed
                    .strip_suffix('B')
                    .or_else(|| trimmed.strip_suffix('b'))
                    .unwrap_or(trimmed);
                match num_str.parse::<usize>() {
                    Ok(offset) => {
                        self.goto_byte_offset(offset);
                        self.set_status_message(
                            t!("goto.jumped_byte", offset = offset).to_string(),
                        );
                    }
                    Err(_) => {
                        self.set_status_message(
                            t!("goto.invalid_byte_offset", input = &input).to_string(),
                        );
                    }
                }
            }
            PromptType::GotoLineScanConfirm => {
                let answer = input.trim().to_lowercase();
                if answer == "y" || answer == "yes" {
                    // Start incremental scan (non-blocking, updates progress in status bar)
                    self.start_incremental_line_scan(true);
                    // The GotoLine prompt will be opened when the scan completes
                    // (in process_line_scan)
                } else {
                    // No scan — open byte offset prompt (exact byte navigation)
                    self.start_prompt(
                        t!("goto.byte_offset_prompt").to_string(),
                        PromptType::GotoByteOffset,
                    );
                }
            }
            PromptType::QuickOpen => {
                // Handle Quick Open confirmation based on prefix
                return self.handle_quick_open_confirm(&input, selected_index);
            }
            PromptType::LiveGrep => {
                // Confirm navigates to the selected suggestion's
                // file:line:col. `confirm_prompt` has already resolved
                // `input` to the selected suggestion's `value` (which
                // packs the location in the standard "path:line:col"
                // format), so parse it directly. (The prompt itself has
                // been taken by `confirm_prompt` and can no longer be
                // read here — relying on `self.prompt` made Resume open
                // the raw query as a file path.)
                use crate::input::quick_open::parse_path_line_col;
                let (path_str, line, column) = parse_path_line_col(&input);
                if !path_str.is_empty() {
                    let resolved = resolve_prompt_path(
                        &*self.authority().filesystem,
                        self.working_dir(),
                        &path_str,
                    );
                    self.open_file_with_jump(resolved, line, column);
                }
            }
            PromptType::SetBackgroundFile => {
                if let Err(e) = self.load_ansi_background(&input) {
                    self.set_status_message(
                        t!("error.background_load_failed", error = e.to_string()).to_string(),
                    );
                }
            }
            PromptType::SetBackgroundBlend => match input.trim().parse::<f32>() {
                Ok(val) => {
                    let clamped = val.clamp(0.0, 1.0);
                    self.background_fade = clamped;
                    self.set_status_message(
                        t!(
                            "error.background_blend_set",
                            value = format!("{:.2}", clamped)
                        )
                        .to_string(),
                    );
                }
                Err(_) => {
                    self.set_status_message(t!("error.invalid_blend", input = &input).to_string());
                }
            },
            PromptType::SetPageWidth => {
                self.handle_set_page_width(&input);
            }
            PromptType::RecordMacro => {
                self.handle_register_input(
                    &input,
                    |editor, c| editor.toggle_macro_recording(c),
                    "Macro",
                );
            }
            PromptType::PlayMacro => {
                self.handle_register_input(&input, |editor, c| editor.play_macro(c), "Macro");
            }
            PromptType::SaveMacroToInit => {
                self.handle_register_input(
                    &input,
                    |editor, c| editor.save_macro_to_init(c),
                    "Macro",
                );
            }
            PromptType::PromoteMacro => {
                self.handle_register_input(
                    &input,
                    |editor, c| editor.promote_macro_to_command(c),
                    "Macro",
                );
            }
            PromptType::SetBookmark => {
                self.handle_register_input(
                    &input,
                    |editor, c| editor.active_window_mut().set_bookmark(c),
                    "Bookmark",
                );
            }
            PromptType::JumpToBookmark => {
                self.handle_register_input(
                    &input,
                    |editor, c| editor.jump_to_bookmark(c),
                    "Bookmark",
                );
            }
            PromptType::Plugin { custom_type } => {
                tracing::info!(
                    "prompt_confirmed: dispatching hook for prompt_type='{}', input='{}', selected_index={:?}",
                    custom_type, input, selected_index
                );
                self.plugin_manager.read().unwrap().run_hook(
                    "prompt_confirmed",
                    HookArgs::PromptConfirmed {
                        prompt_type: custom_type.clone(),
                        input,
                        selected_index,
                    },
                );
                tracing::info!(
                    "prompt_confirmed: hook dispatched for prompt_type='{}'",
                    custom_type
                );
            }
            PromptType::PluginConfirm { id } => {
                // A button writes its id into the prompt's input; that is
                // the answer, whatever it says.
                self.fire_confirm_result(id.clone(), input);
            }
            PromptType::ConfirmRevert => {
                let input_lower = input.trim().to_lowercase();
                let revert_key = t!("prompt.key.revert").to_string().to_lowercase();
                if input_lower == revert_key || input_lower == "revert" {
                    if let Err(e) = self.revert_file() {
                        self.set_status_message(
                            t!("file.revert_failed", error = e.to_string()).to_string(),
                        );
                    }
                } else {
                    self.set_status_message(t!("buffer.revert_cancelled").to_string());
                }
            }
            PromptType::ConfirmSaveConflict => {
                let input_lower = input.trim().to_lowercase();
                if input_lower == "o" || input_lower == "overwrite" {
                    if let Err(e) = self.save() {
                        self.set_status_message(
                            t!("file.save_failed", error = e.to_string()).to_string(),
                        );
                    }
                } else {
                    self.set_status_message(t!("buffer.save_cancelled").to_string());
                }
            }
            PromptType::ConfirmSudoSave {
                info,
                buffer_id,
                close_after_save,
            } => {
                // `info` owns the save's temp file: it is deleted when `info`
                // drops at the end of this arm, whatever the answer.
                let input_lower = input.trim().to_lowercase();
                if input_lower == "y" || input_lower == "yes" {
                    // Hide prompt before starting blocking command to clear the line
                    self.cancel_prompt();

                    let mtime = |this: &Self| {
                        this.authority()
                            .filesystem
                            .metadata(info.dest_path.as_host())
                            .ok()
                            .and_then(|m| m.modified)
                    };
                    let mtime_before = mtime(self);

                    // Read temp file and write via sudo (works for both local and remote)
                    let mut journaled = false;
                    let result = (|| -> anyhow::Result<()> {
                        let data = info.read_content()?;
                        // Told first, as a save's own write tells it, so a
                        // crash on either side of the write leaves something
                        // the next start can settle (#3633, A7).
                        // A workspace server's document is told through its
                        // entry there, which keeps its unsaved text.
                        journaled = match self.active_window().shared_doc_of_buffer(buffer_id) {
                            Some((docs, doc)) => {
                                docs.begin_external_save(doc, &info.dest_path, data.len() as u64)
                            }
                            None => self.buffers().get(&buffer_id).is_some_and(|state| {
                                state
                                    .buffer
                                    .begin_external_save(&info.dest_path, data.len() as u64)
                            }),
                        };
                        self.authority().filesystem.sudo_write(
                            info.dest_path.as_host(),
                            &data,
                            info.mode,
                            info.owner,
                        )?;
                        // The file now holds the full content, so a copy an
                        // earlier interrupted in-place attempt staged for it
                        // is obsolete.
                        crate::model::buffer::save::resolve_inplace_write_recovery(
                            &*self.authority().filesystem,
                            &self.dir_context.recovery_dir(),
                            &info.dest_path,
                        );
                        Ok(())
                    })();

                    match result {
                        Ok(_) => self.finish_sudo_save(
                            buffer_id,
                            info.dest_path.clone(),
                            close_after_save,
                            journaled,
                        ),
                        Err(e) => {
                            tracing::warn!("Sudo save failed: {}", e);
                            match self.active_window().shared_doc_of_buffer(buffer_id) {
                                Some((docs, doc)) => docs.abandon_external_save(doc, journaled),
                                None => {
                                    if let Some(state) = self.buffers().get(&buffer_id) {
                                        state.buffer.abandon_external_save(journaled);
                                    }
                                }
                            }
                            // `sudo tee` truncates and then writes, and the
                            // chmod/chown come after: failing part-way, it
                            // changed the file. That change is our own, not
                            // someone else's (see `Window::torn_by_own_write`).
                            // Nothing changed if it failed before writing
                            // (sudo refused the password, say).
                            if let Some(after) =
                                mtime(self).filter(|after| Some(*after) != mtime_before)
                            {
                                if let Some(state) = self.buffers_mut().get_mut(&buffer_id) {
                                    state
                                        .buffer
                                        .record_torn_write(info.dest_path.clone(), after);
                                }
                                // A workspace server's document: the server
                                // follows the file, and knows it too.
                                if let Some((docs, doc)) =
                                    self.active_window().shared_doc_of_buffer(buffer_id)
                                {
                                    docs.torn_write(doc, info.dest_path.clone(), after);
                                }
                            }
                            self.set_status_message(
                                t!("prompt.sudo_save_failed", error = e.to_string()).to_string(),
                            );
                        }
                    }
                } else {
                    self.set_status_message(t!("buffer.save_cancelled").to_string());
                }
            }
            PromptType::ConfirmInterruptedSave { dest_path } => {
                self.handle_interrupted_save_choice(dest_path, input.trim());
            }
            PromptType::ConfirmOverwriteFile { path } => {
                let input_lower = input.trim().to_lowercase();
                if input_lower == "o" || input_lower == "overwrite" {
                    self.perform_save_file_as(path);
                } else {
                    self.set_status_message(t!("buffer.save_cancelled").to_string());
                }
            }
            PromptType::ConfirmCreateDirectory { path } => {
                let input_lower = input.trim().to_lowercase();
                if input_lower == "c" || input_lower == "create" {
                    if let Some(parent) = path.parent() {
                        if let Err(e) = self.authority().filesystem.create_dir_all(parent.as_host())
                        {
                            self.set_status_message(
                                t!("file.error_saving", error = e.to_string()).to_string(),
                            );
                            return PromptResult::Done;
                        }
                    }
                    self.perform_save_file_as(path);
                } else {
                    self.set_status_message(t!("buffer.save_cancelled").to_string());
                }
            }
            PromptType::ConfirmCloseBuffer { buffer_id } => {
                if self.handle_confirm_close_buffer(&input, buffer_id) {
                    return PromptResult::EarlyReturn;
                }
            }
            PromptType::ConfirmQuitWithModified => {
                if self.handle_confirm_quit_modified(&input) {
                    return PromptResult::EarlyReturn;
                }
            }
            PromptType::ConfirmQuit => {
                self.handle_confirm_quit(&input);
            }
            PromptType::ConfirmQuitDaemon => match input.trim() {
                "detach" => self.should_detach = true,
                "quit" => self.quit_with_prompts(false),
                _ => self.set_status_message(t!("buffer.quit_cancelled").to_string()),
            },
            PromptType::LspRename {
                original_text,
                start_pos,
                end_pos: _,
                overlay_handle,
            } => {
                self.perform_lsp_rename(input, original_text, start_pos, overlay_handle);
            }
            PromptType::FileExplorerRename {
                original_path,
                original_name,
            } => {
                self.perform_file_explorer_rename(original_path, original_name, input);
            }
            PromptType::FileExplorerCreate { parent, is_dir } => {
                self.perform_file_explorer_create(parent, is_dir, input);
            }
            PromptType::ConfirmDeleteFile { path, is_dir } => {
                let input_lower = input.trim().to_lowercase();
                if input_lower == "y" || input_lower == "yes" {
                    self.perform_file_explorer_delete(path, is_dir);
                } else {
                    self.set_status_message(t!("explorer.delete_cancelled").to_string());
                }
            }
            PromptType::ConfirmPasteConflict {
                src,
                dst,
                is_cut,
                from_clipboard,
            } => {
                match input.trim().to_lowercase().as_str() {
                    "o" | "overwrite" => {
                        self.finish_resolved_paste(
                            Vec::new(),
                            vec![(src, dst)],
                            is_cut,
                            from_clipboard,
                        );
                    }
                    "r" | "rename" => {
                        let initial = dst
                            .file_name()
                            .map(|n| n.to_string_lossy().to_string())
                            .unwrap_or_default();
                        let dst_dir = dst
                            .parent()
                            .map(|p| p.to_path_buf())
                            .unwrap_or_else(|| dst.clone());
                        self.start_prompt_with_initial_text(
                            t!("explorer.paste_rename_prompt").to_string(),
                            PromptType::FileExplorerPasteRename {
                                src,
                                dst_dir,
                                is_cut,
                                from_clipboard,
                            },
                            initial,
                        );
                    }
                    "" | "c" | "cancel" => {
                        self.set_status_message(t!("explorer.paste_cancelled").to_string());
                    }
                    _ => {
                        // Unknown input — re-prompt rather than silently
                        // cancel. Losing the clipboard on a typo is
                        // frustrating; make the user explicitly pick a
                        // valid choice.
                        self.confirm_paste_conflict(src, dst, is_cut, from_clipboard);
                    }
                }
            }
            PromptType::FileExplorerPasteRename {
                src,
                dst_dir,
                is_cut,
                from_clipboard,
            } => {
                if input.trim().is_empty() {
                    self.set_status_message(t!("explorer.paste_cancelled").to_string());
                    return PromptResult::Done;
                }
                let style = self.authority().filesystem.style();
                let new_dst = dst_dir
                    .as_host()
                    .under(style)
                    .join_rel(input.trim())
                    .into_path_buf();
                if self.authority().filesystem.exists(new_dst.as_host()) {
                    self.confirm_paste_conflict(src, new_dst, is_cut, from_clipboard);
                } else {
                    self.finish_resolved_paste(
                        vec![(src, new_dst)],
                        Vec::new(),
                        is_cut,
                        from_clipboard,
                    );
                }
            }
            PromptType::ConfirmMultiDelete { paths } => {
                let input_lower = input.trim().to_lowercase();
                if input_lower == "y" || input_lower == "yes" {
                    for path in paths {
                        let is_dir = self
                            .authority()
                            .filesystem
                            .is_dir(path.as_host())
                            .unwrap_or(false);
                        self.perform_file_explorer_delete(path, is_dir);
                    }
                } else {
                    self.set_status_message(t!("explorer.delete_cancelled").to_string());
                }
            }
            PromptType::ConfirmExplorerMove { pairs } => {
                match input.trim().to_lowercase().as_str() {
                    "m" | "move" => self.perform_explorer_move(pairs),
                    _ => self.set_status_message(t!("explorer.move_cancelled").to_string()),
                }
            }
            PromptType::ConfirmMultiPasteConflict {
                safe,
                confirmed,
                mut pending,
                is_cut,
                from_clipboard,
            } => {
                let (cur_src, cur_dst) = pending.remove(0);
                // Case matters here: `o` / `s` act on the current conflict
                // only, `O` / `S` act on all remaining conflicts. No other
                // prompt uses case-sensitive input, so be strict about
                // matching a single char; cancel on explicit `c`; re-prompt
                // on anything else so a typo doesn't drop the whole batch.
                match input.trim() {
                    "o" | "overwrite" => {
                        let mut new_confirmed = confirmed;
                        new_confirmed.push((cur_src, cur_dst));
                        if pending.is_empty() {
                            self.finish_resolved_paste(safe, new_confirmed, is_cut, from_clipboard);
                        } else {
                            self.prompt_next_paste_conflict(
                                safe,
                                new_confirmed,
                                pending,
                                is_cut,
                                from_clipboard,
                            );
                        }
                    }
                    "O" => {
                        let mut new_confirmed = confirmed;
                        new_confirmed.push((cur_src, cur_dst));
                        new_confirmed.extend(pending);
                        self.finish_resolved_paste(safe, new_confirmed, is_cut, from_clipboard);
                    }
                    "s" | "skip" => {
                        if pending.is_empty() {
                            self.finish_resolved_paste(safe, confirmed, is_cut, from_clipboard);
                        } else {
                            self.prompt_next_paste_conflict(
                                safe,
                                confirmed,
                                pending,
                                is_cut,
                                from_clipboard,
                            );
                        }
                    }
                    "S" => {
                        self.finish_resolved_paste(safe, confirmed, is_cut, from_clipboard);
                    }
                    "" | "c" | "cancel" => {
                        self.set_status_message(t!("explorer.paste_cancelled").to_string());
                    }
                    _ => {
                        // Unknown input — re-prompt for the CURRENT conflict
                        // so a typo doesn't cancel the whole pending queue.
                        let mut pending_with_current = vec![(cur_src, cur_dst)];
                        pending_with_current.extend(pending);
                        self.prompt_next_paste_conflict(
                            safe,
                            confirmed,
                            pending_with_current,
                            is_cut,
                            from_clipboard,
                        );
                    }
                }
            }
            PromptType::ConfirmLargeFileEncoding { path } => {
                let input_lower = input.trim().to_lowercase();
                let load_key = t!("file.large_encoding.key.load")
                    .to_string()
                    .to_lowercase();
                let encoding_key = t!("file.large_encoding.key.encoding")
                    .to_string()
                    .to_lowercase();
                let cancel_key = t!("file.large_encoding.key.cancel")
                    .to_string()
                    .to_lowercase();
                // Default (empty input or load key) loads the file
                if input_lower.is_empty() || input_lower == load_key {
                    if let Err(e) = self.open_file_large_encoding_confirmed(&path) {
                        self.set_status_message(
                            t!("file.error_opening", error = e.to_string()).to_string(),
                        );
                    }
                } else if input_lower == encoding_key {
                    // Let user pick a different encoding
                    self.start_open_file_with_encoding_prompt(path);
                } else if input_lower == cancel_key {
                    self.set_status_message(t!("file.open_cancelled").to_string());
                } else {
                    // Unknown input - default to load
                    if let Err(e) = self.open_file_large_encoding_confirmed(&path) {
                        self.set_status_message(
                            t!("file.error_opening", error = e.to_string()).to_string(),
                        );
                    }
                }
            }
            PromptType::StopLspServer => {
                self.handle_stop_lsp_server(&input);
            }
            PromptType::RestartLspServer => {
                self.handle_restart_lsp_server(&input);
            }
            PromptType::SelectTheme { .. } => {
                self.apply_theme(input.trim());
            }
            PromptType::SelectKeybindingMap => {
                self.apply_keybinding_map(input.trim());
            }
            PromptType::SelectCursorStyle => {
                self.apply_cursor_style(input.trim());
            }
            PromptType::SelectLocale => {
                self.apply_locale(input.trim());
            }
            PromptType::CopyWithFormattingTheme => {
                self.copy_selection_with_theme(input.trim());
            }
            PromptType::SwitchToTab => {
                if let Ok(id) = input.trim().parse::<usize>() {
                    self.switch_to_tab(BufferId(id));
                }
            }
            PromptType::RecentFiles => {
                self.open_recent_file(&input);
            }
            PromptType::RecoverUnsavedBuffer => {
                self.recover_unsaved_buffer(&input);
            }
            PromptType::QueryReplaceConfirm => {
                // This is handled by InsertChar, not PromptConfirm
                // But if somehow Enter is pressed, treat it as skip (n)
                if let Some(c) = input.chars().next() {
                    if let Err(e) = self.handle_interactive_replace_key(c) {
                        tracing::warn!("Interactive replace failed: {}", e);
                    }
                }
            }
            PromptType::AddRuler => {
                self.handle_add_ruler(&input);
            }
            PromptType::RemoveRuler => {
                self.handle_remove_ruler(&input);
            }
            PromptType::SetTabSize => {
                self.handle_set_tab_size(&input);
            }
            PromptType::SetLineEnding => {
                self.handle_set_line_ending(&input);
            }
            PromptType::SetEncoding => {
                self.handle_set_encoding(&input);
            }
            PromptType::SetLanguage => {
                self.handle_set_language(&input);
            }
            PromptType::ShellCommand { replace } => {
                self.handle_shell_command(&input, replace);
            }
            PromptType::AsyncPrompt => {
                // Resolve the pending async prompt callback with the input text
                if let Some(callback_id) = self
                    .active_window_mut()
                    .pending_async_prompt_callback
                    .take()
                {
                    // Serialize the input as a JSON string
                    let json = serde_json::to_string(&input).unwrap_or_else(|_| "null".to_string());
                    self.plugin_manager
                        .read()
                        .unwrap()
                        .resolve_callback(callback_id, json);
                }
            }
        }
        PromptResult::Done
    }

    /// Handle SaveFileAs prompt confirmation.
    fn handle_save_file_as(&mut self, input: &str) {
        let full_path =
            resolve_prompt_path(&*self.authority().filesystem, self.working_dir(), input);

        self.save_file_as_with_checks(full_path);
    }

    /// Check for overwrite/missing directory before saving, prompting if needed.
    pub(crate) fn save_file_as_with_checks(&mut self, full_path: std::path::PathBuf) {
        // One path per file, the one a buffer opened on it would have: a
        // symlinked spelling would let the file have a second buffer, and its
        // unsaved work go unfound by whoever opens it.
        let full_path = self
            .active_window()
            .resolve_open_path(&full_path)
            .canonical_path;
        // A file has one buffer, across workspaces and editors: saving this
        // one over a file open in another would make two
        let own = self.active_buffer();
        if let Some(refusal) = self.save_target_refusal(&full_path, own) {
            self.set_status_message(refusal);
            return;
        }

        // Check if we're saving to a different file that already exists
        let current_file_path = self
            .active_state()
            .buffer
            .file_path()
            .map(|p| p.to_path_buf());
        let is_different_file = current_file_path.as_ref() != Some(&full_path);

        // Asked of the filesystem being saved to. `Path::is_file` stats the
        // client: saving onto an existing *remote* file skipped this
        // confirmation entirely, and a path the client happened to have
        // raised it for a file the host does not hold.
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        let target_is_file = fs.is_file(full_path.as_host()).unwrap_or(false);

        if is_different_file && target_is_file {
            // File exists and is different from current - ask for confirmation
            let filename = fs
                .at(full_path.as_host())
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_else(|| full_path.display().to_string());
            let body = t!("buffer.overwrite_confirm", name = &filename).to_string();
            let confirm = Confirm::new(
                t!("dialog.title.file_exists").into_owned(),
                body.clone(),
                vec![
                    Choice::new(
                        t!("dialog.btn.overwrite").into_owned(),
                        "o",
                        Tone::Destructive,
                    ),
                    crate::app::confirm_dialog::cancel(),
                ],
            )
            .detail(full_path.display().to_string())
            .selecting(1);
            self.start_confirm_prompt(
                body,
                PromptType::ConfirmOverwriteFile { path: full_path },
                confirm,
            );
            return;
        }

        // Check if parent directory exists — split under the saving
        // filesystem's rules, so the directory asked about is the one the
        // file would actually land in.
        if let Some(parent) = fs.at(full_path.as_host()).parent() {
            if !parent.as_os_str().is_empty() && !fs.exists(parent) {
                let dir_name = fs
                    .at(parent)
                    .rel_to(self.working_dir().as_host())
                    // Shown in a dialog, so spelled the host's way.
                    .map(|rel| fs.style().respell_relative(&rel))
                    .unwrap_or_else(|| parent.to_string_lossy().into_owned());
                let confirm = crate::app::confirm_dialog::create_directory(&dir_name);
                self.start_confirm_prompt(
                    confirm.body.clone(),
                    PromptType::ConfirmCreateDirectory { path: full_path },
                    confirm,
                );
                return;
            }
        }

        // Proceed with save
        self.perform_save_file_as(full_path);
    }

    /// Perform the actual SaveFileAs operation (called after confirmation if needed).
    pub(crate) fn perform_save_file_as(&mut self, full_path: std::path::PathBuf) {
        let before_idx = self.active_event_log().current_index();
        let before_len = self.active_event_log().len();
        tracing::debug!(
            "SaveFileAs BEFORE: event_log index={}, len={}",
            before_idx,
            before_len
        );

        let active_buffer = self.active_buffer();
        match self.save_shared_doc_as(self.active_window.clone(), active_buffer, &full_path) {
            Ok(()) => {
                // The content is in the file now. Left behind, the entry came
                // back as an unsaved buffer at the next switch to this
                // workspace (issue #3626). Deleted here, while the buffer's
                // metadata still names it: the metadata is replaced below.
                if let Err(e) = self.delete_buffer_recovery(active_buffer) {
                    tracing::warn!("Failed to delete recovery entry after Save As: {e}");
                }
                let after_save_idx = self.active_event_log().current_index();
                let after_save_len = self.active_event_log().len();
                tracing::debug!(
                    "SaveFileAs AFTER the server's save: event_log index={}, len={}",
                    after_save_idx,
                    after_save_len
                );

                let metadata = BufferMetadata::with_file(
                    &*std::sync::Arc::clone(&self.authority().filesystem),
                    full_path.clone(),
                    &full_path,
                    self.working_dir(),
                    self.authority().programs().path_translation.as_ref(),
                    self.config.editor.auto_read_only,
                );
                let active_buffer = self.active_buffer();
                self.active_window_mut()
                    .buffer_metadata
                    .insert(active_buffer, metadata);

                // Auto-detect language if it's currently "text"
                // This ensures syntax highlighting works immediately after "Save As"
                let mut language_changed = false;
                let mut new_language = String::new();
                let __buffer_id = self.active_buffer();
                if let Some(state) = self
                    .windows
                    .get_mut(&self.active_window)
                    .map(|w| &mut w.buffers)
                    .expect("active window present")
                    .get_mut(&__buffer_id)
                {
                    if state.language == "text" {
                        let first_line = state.buffer.first_line_lossy();
                        let detected =
                            crate::primitives::detected_language::DetectedLanguage::from_path(
                                &full_path,
                                first_line.as_deref(),
                                &self.grammar_registry,
                                &self.config.languages,
                                state.buffer.filesystem().as_ref(),
                            );
                        new_language = detected.name.clone();
                        state.apply_language(detected);
                        state.apply_buffer_config(&self.config);
                        language_changed = new_language != "text";
                    }
                }
                if language_changed {
                    #[cfg(feature = "plugins")]
                    self.update_plugin_state_snapshot();
                    self.plugin_manager.read().unwrap().run_hook(
                        "language_changed",
                        crate::services::plugins::hooks::HookArgs::LanguageChanged {
                            buffer_id: self.active_buffer(),
                            language: new_language,
                        },
                    );
                }

                self.active_event_log_mut().mark_saved();
                tracing::debug!(
                    "SaveFileAs AFTER mark_saved: event_log index={}, len={}",
                    self.active_event_log().current_index(),
                    self.active_event_log().len()
                );

                self.active_window_mut().notify_lsp_save();

                self.emit_event(
                    crate::model::control_event::events::FILE_SAVED.name,
                    serde_json::json!({"path": full_path.display().to_string()}),
                );

                self.plugin_manager.read().unwrap().run_hook(
                    "after_file_save",
                    crate::services::plugins::hooks::HookArgs::AfterFileSave {
                        buffer_id: self.active_buffer(),
                        window_id: self.active_window.clone(),
                        path: full_path.clone(),
                    },
                );

                if let Some(buffer_to_close) = self.active_window_mut().pending_close_buffer.take()
                {
                    if let Err(e) = self.close_confirmed_buffer(buffer_to_close) {
                        self.set_status_message(
                            t!("file.saved_cannot_close", error = e.to_string()).to_string(),
                        );
                    } else {
                        self.set_status_message(t!("buffer.saved_and_closed").to_string());
                    }
                } else if self.has_pending_quit_unnamed_save() {
                    // Pop the buffer we just saved off the head of the queue,
                    // then either advance to the next unnamed buffer or quit.
                    let just_saved = self.active_buffer();
                    self.active_window_mut()
                        .pending_quit_unnamed_save
                        .retain(|id| *id != just_saved);
                    self.set_status_message(
                        t!("file.saved_as", path = full_path.display().to_string()).to_string(),
                    );
                    if !self.start_next_quit_save_as() {
                        self.should_quit = true;
                    }
                } else {
                    self.set_status_message(
                        t!("file.saved_as", path = full_path.display().to_string()).to_string(),
                    );
                }
            }
            Err(e) => {
                self.active_window_mut().pending_close_buffer = None;
                // A failed Save-As during the save-and-quit chain means we
                // can't honor the user's intent to save everything; abandon
                // the quit rather than silently dropping the remaining
                // unnamed buffers.
                self.clear_pending_quit_unnamed_save();
                self.set_status_message(t!("file.error_saving", error = e.to_string()).to_string());
            }
        }
    }

    /// Handle SetPageWidth prompt confirmation.
    fn handle_set_page_width(&mut self, input: &str) {
        let active_split = self.effective_active_split();
        let trimmed = input.trim();

        if trimmed.is_empty() {
            if let Some(vs) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&active_split)
            {
                vs.buffer_tab_state_mut().compose_width = None;
            }
            self.set_status_message(t!("settings.page_width_cleared").to_string());
        } else {
            match trimmed.parse::<u16>() {
                Ok(val) if val > 0 => {
                    if let Some(vs) = self
                        .active_window_mut()
                        .split_view_states_mut()
                        .get_mut(&active_split)
                    {
                        vs.buffer_tab_state_mut().compose_width = Some(val);
                    }
                    self.set_status_message(t!("settings.page_width_set", value = val).to_string());
                }
                _ => {
                    self.set_status_message(
                        t!("error.invalid_page_width", input = input).to_string(),
                    );
                }
            }
        }
    }

    /// Handle AddRuler prompt confirmation.
    fn handle_add_ruler(&mut self, input: &str) {
        let trimmed = input.trim();
        match trimmed.parse::<usize>() {
            Ok(col) if col > 0 => {
                let active_split = self.effective_active_split();
                if let Some(view_state) = self
                    .active_window_mut()
                    .split_view_states_mut()
                    .get_mut(&active_split)
                {
                    if !view_state.buffer_tab_state_mut().rulers.contains(&col) {
                        view_state.buffer_tab_state_mut().rulers.push(col);
                        view_state.buffer_tab_state_mut().rulers.sort();
                    }
                }
                // Persist to user config
                let new_rulers = self
                    .active_window()
                    .split_view_states()
                    .get(&active_split)
                    .map(|vs| vs.buffer_tab_state().rulers.clone())
                    .unwrap_or_default();
                self.config_mut().editor.rulers = new_rulers;
                self.save_rulers_to_config();
                self.set_status_message(t!("rulers.added", column = col).to_string());
            }
            Ok(_) => {
                self.set_status_message(t!("rulers.must_be_positive").to_string());
            }
            Err(_) => {
                self.set_status_message(t!("rulers.invalid_column", input = input).to_string());
            }
        }
    }

    /// Handle RemoveRuler prompt confirmation.
    fn handle_remove_ruler(&mut self, input: &str) {
        let trimmed = input.trim();
        if let Ok(col) = trimmed.parse::<usize>() {
            let active_split = self.effective_active_split();
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&active_split)
            {
                view_state
                    .buffer_tab_state_mut()
                    .rulers
                    .retain(|&r| r != col);
            }
            // Persist to user config
            let new_rulers = self
                .active_window()
                .split_view_states()
                .get(&active_split)
                .map(|vs| vs.buffer_tab_state().rulers.clone())
                .unwrap_or_default();
            self.config_mut().editor.rulers = new_rulers;
            self.save_rulers_to_config();
            self.set_status_message(t!("rulers.removed", column = col).to_string());
        }
    }

    /// Save the current rulers setting to the user's config file
    fn save_rulers_to_config(&mut self) {
        if let Err(e) = self
            .authority()
            .filesystem
            .create_dir_all(self.dir_context.config_dir.as_host())
        {
            tracing::warn!("Failed to create config directory: {}", e);
            return;
        }
        let resolver =
            ConfigResolver::new(self.dir_context.clone(), self.working_dir().to_path_buf());
        // Save just this key, so removing the last ruler (the default, an
        // empty list) removes `rulers` from the file rather than leaving the
        // old value in it (#3800).
        if let Err(e) =
            resolver.save_setting_to_layer(&self.config, "/editor/rulers", ConfigLayer::User)
        {
            tracing::warn!("Failed to save rulers to config: {}", e);
        }
    }

    /// Handle SetTabSize prompt confirmation.
    fn handle_set_tab_size(&mut self, input: &str) {
        let buffer_id = self.active_buffer();
        let trimmed = input.trim();

        match trimmed.parse::<usize>() {
            Ok(val) if val > 0 => {
                if let Some(state) = self
                    .windows
                    .get_mut(&self.active_window)
                    .map(|w| &mut w.buffers)
                    .expect("active window present")
                    .get_mut(&buffer_id)
                {
                    // A pin, like the other "(Current Buffer)" settings: a
                    // config reload re-resolving the buffer keeps it, and
                    // "Reset Buffer Settings" drops it.
                    state.buffer_settings.tab_size_override = Some(val);
                    state.buffer_settings.tab_size = val;
                }
                self.set_status_message(t!("settings.tab_size_set", value = val).to_string());
            }
            Ok(_) => {
                self.set_status_message(t!("settings.tab_size_positive").to_string());
            }
            Err(_) => {
                self.set_status_message(t!("error.invalid_tab_size", input = input).to_string());
            }
        }
    }

    /// Handle SetLineEnding prompt confirmation.
    fn handle_set_line_ending(&mut self, input: &str) {
        use crate::model::buffer::LineEnding;
        use crate::workspace_server::protocol::msg::DocSet;

        // Extract the line ending code from the input (e.g., "LF" from "LF (Unix/Linux/Mac)")
        let trimmed = input.trim();
        let code = trimmed.split_whitespace().next().unwrap_or(trimmed);

        let line_ending = match code.to_uppercase().as_str() {
            "LF" => Some(LineEnding::LF),
            "CRLF" => Some(LineEnding::CRLF),
            "CR" => Some(LineEnding::CR),
            _ => None,
        };

        match line_ending {
            Some(le) => {
                self.active_state_mut().buffer.set_line_ending(le);
                self.set_doc_format(self.active_buffer(), |doc| DocSet {
                    doc,
                    line_ending: Some(le.display_name().to_string()),
                    encoding: None,
                    language: None,
                });
                self.set_status_message(
                    t!("settings.line_ending_set", value = le.display_name()).to_string(),
                );
            }
            None => {
                self.set_status_message(t!("error.unknown_line_ending", input = input).to_string());
            }
        }
    }

    /// Handle SetEncoding prompt confirmation.
    fn handle_set_encoding(&mut self, input: &str) {
        use crate::model::buffer::Encoding;
        use crate::workspace_server::protocol::msg::DocSet;

        let trimmed = input.trim();

        // First try to match the full input against encoding display names
        // This handles multi-word names like "UTF-16 LE" and "UTF-8 BOM"
        let encoding = Encoding::all()
            .iter()
            .find(|enc| enc.display_name().eq_ignore_ascii_case(trimmed))
            .copied()
            .or_else(|| {
                // If no match, try extracting before the parenthesis (e.g., "UTF-8" from "UTF-8 (Unicode)")
                let before_paren = trimmed.split('(').next().unwrap_or(trimmed).trim();
                Encoding::all()
                    .iter()
                    .find(|enc| enc.display_name().eq_ignore_ascii_case(before_paren))
                    .copied()
            });

        match encoding {
            Some(enc) => {
                self.active_state_mut().buffer.set_encoding(enc);
                self.set_doc_format(self.active_buffer(), |doc| DocSet {
                    doc,
                    line_ending: None,
                    encoding: Some(enc.display_name().to_string()),
                    language: None,
                });
                self.set_status_message(format!("Encoding set to {}", enc.display_name()));
            }
            None => {
                self.set_status_message(format!("Unknown encoding: {}", input));
            }
        }
    }

    /// Handle OpenFileWithEncoding prompt confirmation.
    /// Opens a file with a specific encoding (no auto-detection).
    ///
    /// For large files with non-resynchronizable encodings, shows a confirmation prompt
    /// before loading the entire file into memory.
    fn handle_open_file_with_encoding(&mut self, path: &std::path::Path, input: &str) {
        use crate::model::buffer::Encoding;
        use crate::view::prompt::PromptType;

        let trimmed = input.trim();

        // Parse the encoding from input
        let encoding = Encoding::all()
            .iter()
            .find(|enc| enc.display_name().eq_ignore_ascii_case(trimmed))
            .copied()
            .or_else(|| {
                let before_paren = trimmed.split('(').next().unwrap_or(trimmed).trim();
                Encoding::all()
                    .iter()
                    .find(|enc| enc.display_name().eq_ignore_ascii_case(before_paren))
                    .copied()
            });

        match encoding {
            Some(enc) => {
                // Check if this is a large file with non-resynchronizable encoding
                // If so, show confirmation prompt before loading
                let threshold = self.config.editor.large_file_threshold_bytes as usize;
                let file_size = self
                    .authority()
                    .filesystem
                    .metadata(path.as_host())
                    .map(|m| m.size as usize)
                    .unwrap_or(0);

                if file_size >= threshold && enc.requires_full_file_load() {
                    // Show confirmation prompt for large file with non-resynchronizable encoding
                    let confirm = crate::app::confirm_dialog::large_file_encoding(
                        enc.display_name(),
                        file_size,
                        path,
                    );
                    self.start_confirm_prompt(
                        confirm.body.clone(),
                        PromptType::ConfirmLargeFileEncoding {
                            path: path.to_path_buf(),
                        },
                        confirm,
                    );
                    return;
                }

                // Reset key context to Normal so editor gets focus
                self.active_window_mut().key_context =
                    crate::input::keybindings::KeyContext::Normal;

                // Open the file with the specified encoding
                if let Err(e) = self.open_file_with_encoding(path, enc) {
                    self.set_status_message(
                        t!("file.error_opening", error = e.to_string()).to_string(),
                    );
                } else {
                    self.set_status_message(format!(
                        "Opened {} with {} encoding",
                        path.display(),
                        enc.display_name()
                    ));
                }
            }
            None => {
                self.set_status_message(format!("Unknown encoding: {}", input));
            }
        }
    }

    /// Handle ReloadWithEncoding prompt confirmation.
    /// Reloads the current file with a specific encoding.
    fn handle_reload_with_encoding(&mut self, input: &str) {
        use crate::model::buffer::Encoding;

        let trimmed = input.trim();

        // Parse the encoding from input
        let encoding = Encoding::all()
            .iter()
            .find(|enc| enc.display_name().eq_ignore_ascii_case(trimmed))
            .copied()
            .or_else(|| {
                let before_paren = trimmed.split('(').next().unwrap_or(trimmed).trim();
                Encoding::all()
                    .iter()
                    .find(|enc| enc.display_name().eq_ignore_ascii_case(before_paren))
                    .copied()
            });

        match encoding {
            Some(enc) => {
                // Reload the file with the specified encoding
                if let Err(e) = self.reload_with_encoding(enc) {
                    self.set_status_message(format!("Failed to reload: {}", e));
                } else {
                    self.set_status_message(format!(
                        "Reloaded with {} encoding",
                        enc.display_name()
                    ));
                }
            }
            None => {
                self.set_status_message(format!("Unknown encoding: {}", input));
            }
        }
    }

    /// Re-resolve the buffer's language-dependent settings (whitespace
    /// visibility, tabs, auto-close/surround, indentation guides, …) from the
    /// current config after its language changed. This applies the new
    /// language's overrides (and restores config defaults when switching away
    /// from a language that overrode them), matching what the file-open path
    /// does so a manual **Set Language** stays consistent with opening a file
    /// of that type (issue #2580).
    fn refresh_buffer_config(&mut self, buffer_id: fresh_core::BufferId) {
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&buffer_id)
        {
            state.apply_buffer_config(&self.config);
        }
    }

    /// Handle SetLanguage prompt confirmation.
    fn handle_set_language(&mut self, input: &str) {
        use crate::primitives::detected_language::DetectedLanguage;
        use crate::workspace_server::protocol::msg::DocSet;

        let trimmed = input.trim();

        // Check for "Plain Text" (no highlighting)
        if trimmed == "Plain Text" || trimmed.to_lowercase() == "text" {
            let buffer_id = self.active_buffer();
            if let Some(state) = self
                .windows
                .get_mut(&self.active_window)
                .map(|w| &mut w.buffers)
                .expect("active window present")
                .get_mut(&buffer_id)
            {
                state.apply_language(DetectedLanguage::plain_text());
                self.set_status_message("Language set to Plain Text".to_string());
            }
            self.set_doc_format(buffer_id, |doc| DocSet {
                doc,
                line_ending: None,
                encoding: None,
                language: Some(None),
            });
            self.refresh_buffer_config(buffer_id);
            #[cfg(feature = "plugins")]
            self.update_plugin_state_snapshot();
            self.plugin_manager.read().unwrap().run_hook(
                "language_changed",
                crate::services::plugins::hooks::HookArgs::LanguageChanged {
                    buffer_id: self.active_buffer(),
                    language: "text".to_string(),
                },
            );
            return;
        }

        // Try to find the syntax by name and resolve canonical language ID from config
        if let Some(detected) = DetectedLanguage::from_syntax_name(
            trimmed,
            &self.grammar_registry,
            &self.config.languages,
        ) {
            let language = detected.name.clone();
            let buffer_id = self.active_buffer();
            if let Some(state) = self
                .windows
                .get_mut(&self.active_window)
                .map(|w| &mut w.buffers)
                .expect("active window present")
                .get_mut(&buffer_id)
            {
                state.apply_language(detected);
                self.set_status_message(format!("Language set to {}", trimmed));
            }
            let id = language.clone();
            self.set_doc_format(buffer_id, |doc| DocSet {
                doc,
                line_ending: None,
                encoding: None,
                language: Some(Some(id)),
            });
            self.refresh_buffer_config(buffer_id);
            #[cfg(feature = "plugins")]
            self.update_plugin_state_snapshot();
            self.plugin_manager.read().unwrap().run_hook(
                "language_changed",
                crate::services::plugins::hooks::HookArgs::LanguageChanged {
                    buffer_id,
                    language,
                },
            );
        } else {
            // apply_language_config ensures user-configured languages (even
            // without a backing grammar, like a bare "fish" entry) appear in
            // the catalog, so from_syntax_name already handles that case.
            self.set_status_message(format!("Unknown language: {}", input));
        }
    }

    /// Handle register-based input (macros, bookmarks).
    fn handle_register_input<F>(&mut self, input: &str, action: F, register_type: &str)
    where
        F: FnOnce(&mut Self, char),
    {
        if let Some(c) = input.trim().chars().next() {
            if c.is_ascii_digit() {
                action(self, c);
            } else {
                self.set_status_message(
                    t!("register.must_be_digit", "type" = register_type).to_string(),
                );
            }
        } else {
            self.set_status_message(t!("register.not_specified").to_string());
        }
    }

    /// Mark `buffer_id` saved to `path` after the sudo write put its
    /// content there, and close it when the save was Save on closing its
    /// tab.
    ///
    /// By id, not "the active buffer": the prompt may have been opened for a
    /// buffer other than the one active now. The finalize (on-save actions
    /// included) runs with it active, as for any save.
    fn finish_sudo_save(
        &mut self,
        buffer_id: BufferId,
        path: std::path::PathBuf,
        close_after_save: bool,
        journaled: bool,
    ) {
        let Some(state) = self.buffers_mut().get_mut(&buffer_id) else {
            // Gone while the prompt was open; the file is written regardless.
            tracing::warn!("Buffer {buffer_id:?} closed before its sudo save finished");
            return;
        };
        if let Err(e) = state.buffer.finalize_external_save(path.clone(), journaled) {
            tracing::warn!("Failed to finalize sudo save: {}", e);
            self.set_status_message(
                t!("prompt.sudo_save_failed", error = e.to_string()).to_string(),
            );
            return;
        }
        // A workspace server's document: the file holds its text now.
        if let Some((docs, doc)) = self.active_window().shared_doc_of_buffer(buffer_id) {
            docs.saved_externally(doc);
        }
        let old_active = self.active_buffer();
        self.set_active_buffer(buffer_id);
        let finalized = self.finalize_save(Some(path));
        if old_active != buffer_id && self.buffers().contains_key(&old_active) {
            self.set_active_buffer(old_active);
        }
        if let Err(e) = finalized {
            tracing::warn!("Failed to finalize save after sudo: {}", e);
            self.set_status_message(
                t!("prompt.sudo_save_failed", error = e.to_string()).to_string(),
            );
            return;
        }
        if close_after_save {
            match self.close_confirmed_buffer(buffer_id) {
                Ok(()) => self.set_status_message(t!("buffer.saved_and_closed").to_string()),
                Err(e) => self.set_status_message(
                    t!("file.saved_cannot_close", error = e.to_string()).to_string(),
                ),
            }
        }
    }

    /// Make `split_id` the active split without changing its tabs.
    fn activate_split(&mut self, split_id: crate::model::event::LeafId) {
        self.active_window_mut()
            .split_manager_mut()
            .set_active_split(split_id);
        self.sync_terminal_mode_to_active_buffer();
    }

    /// Handle ConfirmCloseBuffer prompt. Returns true if early return is needed.
    fn handle_confirm_close_buffer(&mut self, input: &str, buffer_id: BufferId) -> bool {
        let input_lower = input.trim().to_lowercase();
        let save_key = t!("prompt.key.save").to_string().to_lowercase();
        let discard_key = t!("prompt.key.discard").to_string().to_lowercase();

        let first_char = input_lower.chars().next();
        let save_first = save_key.chars().next();
        let discard_first = discard_key.chars().next();

        if first_char == save_first {
            // Save and close
            let has_path = self
                .buffers()
                .get(&buffer_id)
                .map(|s| s.buffer.file_path().is_some())
                .unwrap_or(false);

            let changed_on_disk = self
                .buffers()
                .get(&buffer_id)
                .and_then(|s| s.buffer.file_path())
                .filter(|p| self.changed_on_disk(p).is_some())
                .map(std::path::Path::to_path_buf);
            if let Some(path) = changed_on_disk {
                // Don't write over someone else's change on the way out, and
                // don't close either, which would drop these edits (#3346).
                self.set_status_message(Self::not_saved_changed_on_disk_message(&[path]));
                return true;
            }

            if has_path {
                let old_active = self.active_buffer();
                // Save from a split that shows the buffer. The tab menu can
                // close a tab of an unfocused split, and focusing the buffer
                // in the focused split would add it there as a tab, so the
                // close would no longer find its own split emptied. A
                // buffer-group panel borrowing the buffer is no such split:
                // it is not in the split tree, so it cannot be focused.
                let old_split = self.active_window().split_manager().active_split();
                let host = self
                    .active_window()
                    .split_view_states()
                    .iter()
                    .find(|(&split_id, vs)| {
                        vs.has_buffer(buffer_id)
                            && !self.active_window().is_borrowing_panel(split_id, buffer_id)
                    })
                    .map(|(&split_id, _)| split_id);
                let refocus_after = match host {
                    Some(host) if host != old_split => {
                        self.activate_split(host);
                        Some(old_split)
                    }
                    _ => None,
                };
                self.set_active_buffer(buffer_id);
                match self.save_active(true) {
                    Ok(SaveProgress::Saved) => {}
                    // The save waits on a prompt (sudo, a missing
                    // directory): closing now would drop the edits before
                    // they are written. The sudo prompt closes the buffer
                    // itself once saved; it stays on screen meanwhile, as
                    // what the prompt is about.
                    Ok(SaveProgress::Pending) => return true,
                    Err(e) => {
                        self.set_status_message(
                            t!("file.save_failed", error = e.to_string()).to_string(),
                        );
                        if let Some(split_id) = refocus_after {
                            self.activate_split(split_id);
                        }
                        self.set_active_buffer(old_active);
                        return true; // Early return
                    }
                }
                if let Some(split_id) = refocus_after {
                    self.activate_split(split_id);
                }
                self.set_active_buffer(old_active);
                if let Err(e) = self.close_confirmed_buffer(buffer_id) {
                    self.set_status_message(
                        t!("file.cannot_close", error = e.to_string()).to_string(),
                    );
                } else {
                    self.set_status_message(t!("buffer.saved_and_closed").to_string());
                }
            } else {
                self.active_window_mut().pending_close_buffer = Some(buffer_id);
                self.start_prompt_with_initial_text(
                    t!("file.save_as_prompt").to_string(),
                    PromptType::SaveFileAs,
                    String::new(),
                );
            }
        } else if first_char == discard_first {
            // Discard and close
            if let Err(e) = self.close_confirmed_buffer(buffer_id) {
                self.set_status_message(t!("file.cannot_close", error = e.to_string()).to_string());
            } else {
                self.set_status_message(t!("buffer.changes_discarded").to_string());
            }
        } else {
            self.set_status_message(t!("buffer.close_cancelled").to_string());
        }
        false
    }

    /// Handle ConfirmQuit prompt (the `editor.confirm_quit` opt-in for
    /// clean sessions, issue #2030). Treats the localized yes/quit key
    /// or `"yes"` as confirmation; anything else (including Esc, which
    /// arrives as empty input) cancels.
    fn handle_confirm_quit(&mut self, input: &str) {
        let input_trim = input.trim().to_lowercase();
        let quit_first = t!("prompt.key.quit")
            .to_string()
            .to_lowercase()
            .chars()
            .next();
        let first_char = input_trim.chars().next();
        let confirms = first_char == quit_first || first_char == Some('y') || input_trim == "yes";
        if confirms {
            // Only now, with the quit confirmed, does auto-save write
            // anything; what it can't write is asked about instead.
            self.quit_after_auto_save();
        } else {
            self.set_status_message(t!("buffer.quit_cancelled").to_string());
        }
    }

    /// Handle ConfirmQuitWithModified prompt. Returns true if early return is needed.
    fn handle_confirm_quit_modified(&mut self, input: &str) -> bool {
        let input_lower = input.trim().to_lowercase();
        let save_key = t!("prompt.key.save").to_string().to_lowercase();
        let discard_key = t!("prompt.key.discard").to_string().to_lowercase();
        let quit_key = t!("prompt.key.quit").to_string().to_lowercase();

        let first_char = input_lower.chars().next();
        let save_first = save_key.chars().next();
        let discard_first = discard_key.chars().next();
        let quit_first = quit_key.chars().next();

        if first_char == save_first {
            // Save all modified file-backed buffers to disk first.
            match self.save_all_on_exit() {
                Ok(outcome)
                    if !outcome.failed.is_empty() || !outcome.changed_on_disk.is_empty() =>
                {
                    // Quitting now would drop the edits that couldn't be
                    // written (a file that needs sudo, one changed on disk
                    // we refused to overwrite); stay so the user can decide.
                    if let Some(msg) = Self::not_saved_message(&outcome) {
                        self.set_status_message(msg);
                    }
                    return true;
                }
                Ok(outcome) => {
                    tracing::info!("Saved {} buffer(s) on exit", outcome.saved);
                }
                Err(e) => {
                    self.set_status_message(
                        t!("file.save_failed", error = e.to_string()).to_string(),
                    );
                    return true; // Early return, stay in editor
                }
            }

            // Modified unnamed buffers don't have a path yet — chain a Save As
            // prompt for each one before actually quitting, so the user's
            // intent ("save everything") is honored instead of silently
            // dropping their content.
            self.queue_unnamed_modified_buffers_for_quit();
            if !self.start_next_quit_save_as() {
                self.should_quit = true;
            }
        } else if first_char == discard_first {
            self.discard_unsaved_changes_and_quit();
        } else if first_char == quit_first && self.config.editor.hot_exit {
            // Quit without saving — changes will be preserved via hot exit recovery
            self.should_quit = true;
        } else {
            // Cancel (default)
            self.set_status_message(t!("buffer.quit_cancelled").to_string());
        }
        false
    }

    /// Quit, throwing away every unsaved change: the quit prompt's Discard.
    ///
    /// Clearing modified is what stops `end_recovery_session` preserving
    /// these under hot_exit — the user asked to throw them away. Every
    /// workspace, since the prompt counted every workspace: otherwise the
    /// others' recovery data silently resurrects the changes (issue #3189).
    pub(crate) fn discard_unsaved_changes_and_quit(&mut self) {
        for window in self.windows.values_mut() {
            discard_unsaved_changes(window);
        }
        self.should_quit = true;
    }

    /// `force_quit` (vi's `:q!` and `ZQ`): quit, throwing away the unsaved
    /// changes in the workspace the user is looking at. Nothing asked about
    /// the other workspaces, so their unsaved work is left to hot exit, as
    /// a plain quit leaves it.
    pub(crate) fn force_quit(&mut self) {
        discard_unsaved_changes(self.active_window_mut());
        self.should_quit = true;
    }

    /// Handle StopLspServer prompt confirmation.
    ///
    /// Input format: `"language"` (stops all servers) or `"language/server_name"`
    /// (stops a specific server).
    pub fn handle_stop_lsp_server(&mut self, input: &str) {
        let input = input.trim();
        if input.is_empty() {
            return;
        }

        // Parse "language/server_name" or just "language"
        let (language, server_name) = if let Some((lang, name)) = input.split_once('/') {
            (lang, Some(name))
        } else {
            (input, None)
        };

        let has_server = self
            .lsp()
            .as_ref()
            .is_some_and(|lsp| lsp.has_handles(language));

        if !has_server {
            self.set_status_message(t!("lsp.server_not_found", language = language).to_string());
            return;
        }

        // Check how many servers remain for this language after the stop.
        // If we're stopping a specific server and others remain, we should
        // only send didClose to that server, not disable LSP for the buffers.
        let stopping_all = server_name.is_none()
            || self
                .lsp()
                .as_ref()
                .map(|lsp| lsp.handle_count(language) <= 1)
                .unwrap_or(true);

        if stopping_all {
            // Send didClose for all buffers of this language BEFORE shutting
            // down the server, so the notifications reach the still-running
            // server and its handles are still present. `disable_lsp_for_buffer`
            // also marks the buffer's metadata as user-disabled and clears
            // per-URI stored diagnostics, which is what we want when the
            // user has asked for the server to go away entirely.
            let buffer_ids: Vec<_> = self
                .buffers()
                .iter()
                .filter(|(_, s)| s.language == language)
                .map(|(id, _)| *id)
                .collect();
            for buffer_id in buffer_ids {
                self.disable_lsp_for_buffer(buffer_id);
            }
        } else if let Some(name) = server_name {
            // Send didClose only to the specific server being stopped.
            // The shared helper below handles clearing this server's
            // diagnostics.
            self.send_did_close_to_server(language, name);
        }

        // Shutdown + clear lsp_server_statuses + clear diagnostics in one
        // step. Without the status clear the indicator stayed stuck at
        // "LSP (on)" after stop (reported 2026-04-13).
        let stopped = self.stop_lsp_server_and_cleanup(language, server_name);

        if !stopped {
            self.set_status_message(t!("lsp.server_not_found", language = language).to_string());
            return;
        }

        // Update config: disable auto_start for the stopped server(s)
        if let Some(lsp_configs) = self.config_mut().lsp.get_mut(language) {
            for c in lsp_configs.as_mut_slice() {
                if let Some(name) = server_name {
                    // Only disable auto_start for the specific server
                    if c.display_name() == name {
                        c.auto_start = false;
                    }
                } else {
                    c.auto_start = false;
                }
            }
            if let Err(e) = self.save_config() {
                tracing::warn!(
                    "Failed to save config after disabling LSP auto-start: {}",
                    e
                );
            } else {
                let config_path = self.dir_context.config_path();
                self.emit_event(
                    "config_changed",
                    serde_json::json!({
                        "path": config_path.to_string_lossy(),
                    }),
                );
            }
        }

        let display = server_name.unwrap_or(language);
        self.set_status_message(t!("lsp.server_stopped", language = display).to_string());
    }

    /// Handle RestartLspServer prompt confirmation.
    ///
    /// Input format: `"language"` (restarts all enabled servers) or
    /// `"language/server_name"` (restarts a specific server).
    pub fn handle_restart_lsp_server(&mut self, input: &str) {
        let input = input.trim();
        if input.is_empty() {
            return;
        }

        // Parse "language/server_name" or just "language"
        let (language, server_name) = if let Some((lang, name)) = input.split_once('/') {
            (lang, Some(name))
        } else {
            (input, None)
        };

        // Get file_path from active buffer for workspace root detection
        let buffer_id = self.active_buffer();
        let file_path = self
            .active_window()
            .buffer_metadata
            .get(&buffer_id)
            .and_then(|meta| meta.file_path().cloned());

        let (success, message) = if let Some(name) = server_name {
            // Restart a specific server
            let __active_id = self.active_window.clone();
            if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
                lsp.manual_restart_server(language, name, file_path.as_deref())
            } else {
                (false, t!("lsp.no_manager").to_string())
            }
        } else {
            // Restart all enabled servers for the language
            let __active_id = self.active_window.clone();
            if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
                lsp.manual_restart(language, file_path.as_deref())
            } else {
                (false, t!("lsp.no_manager").to_string())
            }
        };

        self.active_window_mut().status_message = Some(message);

        if success {
            self.reopen_buffers_for_language(language);
        }
    }

    /// Handle Quick Open prompt confirmation by dispatching through the provider registry
    fn handle_quick_open_confirm(
        &mut self,
        input: &str,
        selected_index: Option<usize>,
    ) -> PromptResult {
        use crate::input::quick_open::QuickOpenResult;

        let context = self.build_quick_open_context();
        let result = if let Some((provider, query)) =
            self.quick_open_registry.get_provider_for_input(input)
        {
            // Resolve the selected suggestion once, so providers don't recompute
            let suggestions = provider.suggestions(query, &context);
            let selected = selected_index.and_then(|i| suggestions.get(i));
            provider.on_select(selected, query, &context)
        } else {
            QuickOpenResult::None
        };

        self.execute_quick_open_result(result)
    }

    /// Map a QuickOpenResult to a PromptResult, executing any necessary side effects
    fn execute_quick_open_result(
        &mut self,
        result: crate::input::quick_open::QuickOpenResult,
    ) -> PromptResult {
        use crate::input::quick_open::QuickOpenResult;

        // Any live goto-line preview must be resolved before executing the
        // result: a GotoLine confirm accepts the preview as-is, everything
        // else (file/buffer/action/etc.) should see the pre-preview state.
        let goto_origin = match &result {
            QuickOpenResult::GotoLine(_) => {
                // Commit the preview: discard the saved snapshot without
                // restoring, since the cursor is already at the target —
                // keeping where it started, for the position history.
                Some(self.take_goto_line_origin())
            }
            _ => {
                self.restore_goto_line_preview_snapshot();
                None
            }
        };

        match result {
            QuickOpenResult::ExecuteAction(action) => PromptResult::ExecuteAction(action),
            QuickOpenResult::OpenFile { path, line, column } => {
                let full_path = self
                    .authority()
                    .filesystem
                    .resolve_typed_path(self.working_dir().as_host(), &path)
                    .into_path_buf();
                self.open_file_with_jump(full_path, line, column);
                PromptResult::Done
            }
            QuickOpenResult::ShowBuffer(buffer_id) => {
                let buffer_id = crate::model::event::BufferId(buffer_id);
                if self
                    .windows
                    .get(&self.active_window)
                    .map(|w| &w.buffers)
                    .expect("active window present")
                    .contains_key(&buffer_id)
                {
                    self.set_active_buffer(buffer_id);
                    if let Some(name) = self.active_state().buffer.file_path() {
                        self.set_status_message(
                            t!("buffer.switched", name = name.display().to_string()).to_string(),
                        );
                    }
                }
                PromptResult::Done
            }
            QuickOpenResult::ShowBufferGroup(group_leaf) => {
                let group_leaf =
                    crate::model::event::LeafId(crate::model::event::SplitId(group_leaf));
                // The group tab lives in exactly one split; find it so the
                // activation targets the same split a click on the tab would.
                let split_id = self
                    .windows
                    .get(&self.active_window)
                    .and_then(|w| w.buffers.splits())
                    .map(|(_, vs)| vs)
                    .and_then(|view_states| {
                        view_states.iter().find_map(|(split_id, vs)| {
                            vs.open_buffers
                                .contains(&crate::view::split::TabTarget::Group(group_leaf))
                                .then_some(*split_id)
                        })
                    });
                if let Some(split_id) = split_id {
                    self.activate_group_tab(split_id, group_leaf);
                }
                PromptResult::Done
            }
            QuickOpenResult::GotoLine(target) => {
                // Large file opened in byte-offset mode: there is no line
                // index yet, so a `:N` target can't be resolved to a byte
                // offset. Offer the same "scan for exact line numbers?" flow
                // as Ctrl+G / Go to Line instead of silently clamping to
                // line 1 and jumping to the wrong place (#2597).
                if !self.active_buffer_has_line_index() {
                    self.start_goto_line_scan_confirm();
                    return PromptResult::Done;
                }
                let buffer_id = self.active_buffer();
                let current_line_1based = self
                    .active_window()
                    .primary_cursor_line(self.effective_active_split(), buffer_id)
                    + 1;
                if let Some(state) = self
                    .windows
                    .get(&self.active_window)
                    .map(|w| &w.buffers)
                    .expect("active window present")
                    .get(&buffer_id)
                {
                    let max_line = state.buffer.line_count().unwrap_or(1);
                    let line = resolve_goto_line_target(target, current_line_1based, max_line);
                    self.goto_line_col(line, None);
                    if let Some(origin) = goto_origin {
                        self.record_goto_line_jump(buffer_id, origin);
                    }
                    self.set_status_message(t!("goto.jumped", line = line).to_string());
                } else {
                    self.set_status_message(t!("status.no_selection").to_string());
                }
                PromptResult::Done
            }
            QuickOpenResult::None => {
                self.set_status_message(t!("status.no_selection").to_string());
                PromptResult::Done
            }
            QuickOpenResult::Error(msg) => {
                self.set_status_message(msg);
                PromptResult::Done
            }
        }
    }

    /// Where a goto-line jump starts from, as `(position, anchor)`: the
    /// cursor from before a live preview moved it, when one did, otherwise
    /// the cursor now. Ends the preview without restoring it.
    fn take_goto_line_origin(&mut self) -> (usize, Option<usize>) {
        let buffer_id = self.active_buffer();
        match self.active_window_mut().goto_line_preview.take() {
            Some(snap) if snap.buffer_id == buffer_id => (snap.position, snap.anchor),
            _ => {
                let primary = *self.active_cursors().primary();
                (primary.position, primary.anchor)
            }
        }
    }

    /// Record a confirmed goto-line jump in the position history, as a
    /// jump to another buffer is: the place it left, then where it landed,
    /// so Go Back returns to the line the jump started from.
    fn record_goto_line_jump(&mut self, buffer_id: BufferId, origin: (usize, Option<usize>)) {
        let primary = *self.active_cursors().primary();
        if primary.position == origin.0 {
            return;
        }
        let ph = &mut self.active_window_mut().position_history;
        ph.commit_pending_movement();
        ph.record_movement(buffer_id, origin.0, origin.1);
        ph.commit_pending_movement();
        ph.record_movement(buffer_id, primary.position, primary.anchor);
    }

    fn open_file_with_jump(
        &mut self,
        full_path: std::path::PathBuf,
        line: Option<usize>,
        column: Option<usize>,
    ) {
        match self.open_file(&full_path) {
            Ok(_) => {
                if let Some(line) = line {
                    self.goto_line_col(line, column);
                }
                // When this path is reached from the FileExplorer key context
                // (Quick Open or LiveGrep started while the explorer was
                // focused), the freshly opened buffer would otherwise stay
                // unfocused — typing would feed the explorer's search filter
                // instead of the editor. The native file browser path
                // (`file_open_open_file_at_location`) already does this reset
                // for the same reason.
                self.active_window_mut().key_context =
                    crate::input::keybindings::KeyContext::Normal;
                self.set_status_message(
                    t!("buffer.opened", name = full_path.display().to_string()).to_string(),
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
    }

    /// Show the next per-conflict prompt in a multi-paste conflict chain.
    fn prompt_next_paste_conflict(
        &mut self,
        safe: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        confirmed: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        pending: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        is_cut: bool,
        from_clipboard: bool,
    ) {
        let name = crate::app::file_explorer::truncate_name_for_prompt(
            &pending[0]
                .1
                .file_name()
                .unwrap_or_default()
                .to_string_lossy(),
            40,
        );
        let confirm = crate::app::confirm_dialog::multi_paste_conflict(&name);
        self.start_confirm_prompt(
            confirm.body.clone(),
            PromptType::ConfirmMultiPasteConflict {
                safe,
                confirmed,
                pending,
                is_cut,
                from_clipboard,
            },
            confirm,
        );
    }
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

/// Mark every buffer of `window` unmodified and drop its pending recovery
/// write, so hot exit does not preserve changes the user threw away.
fn discard_unsaved_changes(window: &mut crate::app::window::Window) {
    // The workspace server keeps its documents' unsaved text (and their
    // recovery): given up there too.
    window.discard_shared_docs();
    for (_, state) in &mut window.buffers {
        state.buffer.clear_modified();
        state.buffer.set_recovery_pending(false);
    }
}

#[cfg(test)]
mod tests {
    use super::parse_path_line_col;

    /// Save As onto a file another running editor has open is refused: the
    /// file isn't written, and this buffer stays what it was.
    #[test]
    fn save_as_onto_a_file_another_editor_has_open_is_refused() {
        let temp = tempfile::TempDir::new().unwrap();
        let editor = || {
            crate::app::Editor::new(
                crate::config::Config::default(),
                80,
                24,
                crate::workspace_server::editor_client::start_server(
                    &crate::config_io::DirectoryContext::for_testing(temp.path()).data_dir,
                ),
                crate::config_io::DirectoryContext::for_testing(temp.path()),
                crate::view::color_support::ColorCapability::TrueColor,
                std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
            )
            .unwrap()
        };
        let file = temp.path().join("f.txt");
        std::fs::write(&file, "theirs\n").unwrap();
        let mut first = editor();
        first.open_file(&file).unwrap();

        let mut second = editor();
        second.new_buffer();
        second.active_state_mut().buffer.insert(0, "mine\n");
        second.save_file_as_with_checks(file.clone());

        let status = second
            .active_window()
            .status_message
            .clone()
            .unwrap_or_default();
        assert!(status.contains("another Fresh"), "not refused: {status:?}");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "theirs\n");
        assert!(second.active_state().buffer.file_path().is_none());
        drop(first);
    }

    #[test]
    fn test_parse_path_line_col_empty() {
        let (path, line, col) = parse_path_line_col("");
        assert_eq!(path, "");
        assert_eq!(line, None);
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_path_line_col_plain_path() {
        let (path, line, col) = parse_path_line_col("src/main.rs");
        assert_eq!(path, "src/main.rs");
        assert_eq!(line, None);
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_path_line_col_line_only() {
        let (path, line, col) = parse_path_line_col("src/main.rs:42");
        assert_eq!(path, "src/main.rs");
        assert_eq!(line, Some(42));
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_path_line_col_line_and_col() {
        let (path, line, col) = parse_path_line_col("src/main.rs:42:10");
        assert_eq!(path, "src/main.rs");
        assert_eq!(line, Some(42));
        assert_eq!(col, Some(10));
    }

    #[test]
    fn test_parse_path_line_col_trimmed() {
        let (path, line, col) = parse_path_line_col("  src/main.rs:5:2  ");
        assert_eq!(path, "src/main.rs");
        assert_eq!(line, Some(5));
        assert_eq!(col, Some(2));
    }

    #[test]
    fn test_parse_path_line_col_zero_line_rejected() {
        let (path, line, col) = parse_path_line_col("src/main.rs:0");
        assert_eq!(path, "src/main.rs:0");
        assert_eq!(line, None);
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_path_line_col_zero_col_rejected() {
        let (path, line, col) = parse_path_line_col("src/main.rs:1:0");
        assert_eq!(path, "src/main.rs:1:0");
        assert_eq!(line, None);
        assert_eq!(col, None);
    }

    #[cfg(windows)]
    #[test]
    fn test_parse_path_line_col_windows_drive() {
        let (path, line, col) = parse_path_line_col(r"C:\src\main.rs:12:3");
        assert_eq!(path, r"C:\src\main.rs");
        assert_eq!(line, Some(12));
        assert_eq!(col, Some(3));
    }
}
