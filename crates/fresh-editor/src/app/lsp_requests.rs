//! LSP (Language Server Protocol) request handling for the Editor.
//!
//! This module contains all methods related to LSP operations including:
//! - Completion requests and response handling
//! - Go-to-definition
//! - Hover documentation
//! - Find references
//! - Signature help
//! - Code actions
//! - Rename operations
//! - Inlay hints

use crate::view::theme::ThemeStyle;
use anyhow::Result as AnyhowResult;
use fresh_i18n::t;
use std::io;
use std::time::{Duration, Instant};

use crate::app::window::LspCompletionCandidate;
use crate::model::event::{BufferId, Event};
use crate::primitives::word_navigation::{find_word_end, find_word_start};
use crate::view::prompt::{Prompt, PromptType};

/// What applying a `WorkspaceEdit` actually did.
pub(crate) struct AppliedEdit {
    /// Text edits and resource operations that changed something.
    pub changes: usize,
    /// Resource operations refused because they would have destroyed a file.
    /// Each has already reported itself on the status line.
    pub refused: usize,
}

use crate::services::lsp::async_handler::LspHandle;
use crate::services::lsp::manager::detect_language;
use crate::types::LspFeature;

use super::{Editor, SemanticTokenRangeRequest};
use crate::workspace_server::host::lsp_edit;

/// Ensure every line in a docstring is separated by a blank line.
///
/// LSP documentation (e.g. from pyright) often uses single newlines between
/// lines, which markdown treats as soft breaks within one paragraph. This
/// doubles all single newlines so each line becomes its own paragraph with
/// spacing between them.
fn space_doc_paragraphs(text: &str) -> String {
    text.replace("\n\n", "\x00").replace(['\n', '\x00'], "\n\n")
}

/// A URI's scheme (`file`, `jdt`, …), read from its text. `Uri::scheme()`
/// returns `Option<&Scheme>` with the fluent-uri 0.1 that lsp-types uses
/// upstream but `&Scheme` with the fluent-uri 0.4 Debian builds it against,
/// so this sticks to `as_str()`, which both have.
fn uri_scheme(uri: &lsp_types::Uri) -> Option<&str> {
    let (scheme, _) = uri.as_str().split_once(':')?;
    let mut chars = scheme.chars();
    let valid = chars.next()?.is_ascii_alphabetic()
        && chars.all(|c| c.is_ascii_alphanumeric() || matches!(c, '+' | '-' | '.'));
    valid.then_some(scheme)
}

/// Whether an LSP range (half-open end, like `[start, end)`) contains the given
/// `(line, character)` LSP position. Zero-length ranges (start == end) are
/// treated as containing their single anchor point so point-style diagnostics
/// still match a hover that lands exactly on them.
fn lsp_range_contains(range: &lsp_types::Range, line: u32, character: u32) -> bool {
    let start = range.start;
    let end = range.end;
    // Before start?
    if line < start.line || (line == start.line && character < start.character) {
        return false;
    }
    // Zero-length range: accept exact anchor match.
    if start.line == end.line && start.character == end.character {
        return line == start.line && character == start.character;
    }
    // After end? (half-open)
    if line > end.line || (line == end.line && character >= end.character) {
        return false;
    }
    true
}

/// Whether an LSP range overlaps the half-open range
/// `[(b_start_line, b_start_char), (b_end_line, b_end_char))`. Zero-length
/// ranges on either side are treated as their single anchor point — so a
/// point cursor matches any diagnostic whose range covers that point, and a
/// point-style diagnostic matches a selection that covers its anchor.
fn lsp_range_overlaps(
    a: &lsp_types::Range,
    b_start_line: u32,
    b_start_char: u32,
    b_end_line: u32,
    b_end_char: u32,
) -> bool {
    let b_is_point = b_start_line == b_end_line && b_start_char == b_end_char;
    if b_is_point {
        return lsp_range_contains(a, b_start_line, b_start_char);
    }
    let a_is_point = a.start.line == a.end.line && a.start.character == a.end.character;
    if a_is_point {
        let (p_line, p_char) = (a.start.line, a.start.character);
        if p_line < b_start_line || (p_line == b_start_line && p_char < b_start_char) {
            return false;
        }
        if p_line > b_end_line || (p_line == b_end_line && p_char >= b_end_char) {
            return false;
        }
        return true;
    }
    // Both have extent. A entirely before B?
    if a.end.line < b_start_line || (a.end.line == b_start_line && a.end.character <= b_start_char)
    {
        return false;
    }
    // A entirely after B?
    if a.start.line > b_end_line || (a.start.line == b_end_line && a.start.character >= b_end_char)
    {
        return false;
    }
    true
}

const SEMANTIC_TOKENS_RANGE_DEBOUNCE_MS: u64 = 50;
const SEMANTIC_TOKENS_RANGE_PADDING_LINES: usize = 10;
const GHOST_TEXT_ID: &str = "ghost-text";

impl Editor {
    /// Clear any active ghost text (inline completion) from the buffer.
    pub(crate) fn clear_ghost_text(&mut self) {
        let buffer_id = {
            let window = self.active_window_mut();
            window.ghost_text_completion = None;
            window.ghost_text_buffer_id.take()
        };

        if let Some(buffer_id) = buffer_id {
            if let Some(state) = self.active_window_mut().buffers.get_mut(&buffer_id) {
                state.virtual_texts.remove_by_id(GHOST_TEXT_ID);
            }
        }
    }

    /// Accept the active inline-completion ghost text, if it still matches
    /// the active buffer and cursor.
    pub(crate) fn accept_ghost_text(&mut self) -> bool {
        let Some(completion) = self.active_window().ghost_text_completion.clone() else {
            return false;
        };

        let buffer_id = self.active_buffer();
        let cursor_count = self.active_cursors().count();
        let cursor = self.active_cursors().primary();
        if buffer_id != completion.buffer_id
            || cursor_count != 1
            || !cursor.collapsed()
            || cursor.position != completion.cursor_position
        {
            self.clear_ghost_text();
            return false;
        }

        let cursor_id = self.active_cursors().primary_id();
        let event = Event::Insert {
            position: completion.cursor_position,
            text: completion.suffix.into(),
            cursor_id,
        };

        self.active_window_mut().cancel_pending_lsp_requests();
        self.clear_ghost_text();
        if self.active_state().popups.top().is_some_and(|popup| {
            matches!(
                popup.resolver,
                crate::view::popup::PopupResolver::Completion
            )
        }) {
            self.hide_popup();
            self.active_window_mut().completion_items = None;
        }
        self.active_event_log_mut().append(event.clone());
        self.apply_event_to_active_buffer(&event);
        true
    }

    /// Request inline completion (ghost text) with an automatic trigger.
    pub(crate) fn request_inline_completion_automatic(&mut self) -> AnyhowResult<()> {
        self.request_inline_completion_with_trigger(
            lsp_types::InlineCompletionTriggerKind::Automatic,
        )
    }

    /// Request inline completion (ghost text) explicitly invoked by the user.
    pub(crate) fn request_inline_completion_invoked(&mut self) -> AnyhowResult<()> {
        self.request_inline_completion_with_trigger(lsp_types::InlineCompletionTriggerKind::Invoked)
    }

    fn request_inline_completion_with_trigger(
        &mut self,
        trigger_kind: lsp_types::InlineCompletionTriggerKind,
    ) -> AnyhowResult<()> {
        if !self.config.editor.enable_ghost_text {
            self.clear_ghost_text();
            return Ok(());
        }

        self.clear_ghost_text();

        let (buffer_id, line, character, language) = {
            let state = self.active_state();
            let cursor_count = self.active_cursors().count();
            let cursor = self.active_cursors().primary();
            if cursor_count != 1 || !cursor.collapsed() {
                self.clear_ghost_text();
                return Ok(());
            }

            let path = match state.buffer.file_path() {
                Some(path) => path,
                None => return Ok(()),
            };

            let language = match detect_language(
                path,
                &self.config.languages,
                state.buffer.filesystem().as_ref(),
            ) {
                Some(language) => language,
                None => return Ok(()),
            };

            let cursor_pos = cursor.position;
            let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
            (self.active_buffer(), line, character, language)
        };

        let inline_supported = self
            .lsp()
            .and_then(|lsp| lsp.inline_completion_support(&language));

        if inline_supported == Some(false) {
            self.clear_ghost_text();
            return Ok(());
        }

        if let Some(pending_id) = self
            .active_window_mut()
            .pending_inline_completion_request
            .take()
        {
            self.active_window_mut().send_lsp_cancel_request(pending_id);
        }

        let request_id = self.active_window_mut().next_lsp_request_id;
        let sent = self
            .with_lsp_for_buffer_inline_completion(buffer_id, |handle, uri, _language| {
                let result = handle.inline_completion(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                    trigger_kind,
                    None,
                );
                if result.is_ok() {
                    tracing::info!(
                        "Requested inline completion at {}:{}:{}",
                        uri.as_str(),
                        line,
                        character
                    );
                }
                result.is_ok()
            })
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut().pending_inline_completion_request = Some(request_id);
        }

        Ok(())
    }

    /// Handle LSP completion response.
    /// Supports merging from multiple servers: first response creates the menu,
    /// subsequent responses extend it.
    pub(crate) fn handle_completion_response(
        &mut self,
        request_id: u64,
        items: Vec<lsp_types::CompletionItem>,
    ) -> AnyhowResult<()> {
        // Check if this is one of the pending completion requests. Removing
        // it also names the server that answered — the candidates below are
        // only resolvable against that one.
        let Some(server) = self
            .active_window_mut()
            .pending_completion_requests
            .remove(&request_id)
        else {
            tracing::debug!(
                "Ignoring completion response for outdated request {}",
                request_id
            );
            return Ok(());
        };

        if items.is_empty() {
            tracing::debug!("No completion items received");
            if self.active_window().pending_completion_requests.is_empty()
                && self.active_window().completion_items.is_none()
            {
                // All servers responded with nothing — fall back to buffer-word completions,
                // matching the behaviour when no LSP servers are available at all.
                self.show_buffer_word_completion_popup();
            }
            return Ok(());
        }

        // Get the partial word at cursor to filter completions
        let prefix = self.completion_word_prefix();

        let any_new_match = items.iter().any(|item| self.completion_item_matches(item));

        if !any_new_match && self.active_window().completion_items.is_none() {
            tracing::debug!("No completion items match prefix '{}'", prefix);
            return Ok(());
        }

        // Store/extend original items for type-to-filter (merge from
        // multiple servers). This is the merge point, so it is also where
        // each candidate's origin has to be stamped on: once several
        // servers' results sit in one list, nothing else can tell them
        // apart.
        let response = self.active_window().completion_responses;
        self.active_window_mut().completion_responses += 1;
        let candidates =
            items
                .into_iter()
                .enumerate()
                .map(|(ordinal, item)| LspCompletionCandidate {
                    id: format!("lsp:{response}:{ordinal}"),
                    item,
                    server: Some(server),
                });
        match &mut self.active_window_mut().completion_items {
            Some(existing) => {
                existing.extend(candidates);
                tracing::debug!("Extended completion items, now {} total", existing.len());
            }
            None => {
                self.active_window_mut().completion_items = Some(candidates.collect());
            }
        }

        // Only the *LSP* results open the popup from this path; a response
        // that leaves nothing matching is not a reason to show buffer-word
        // candidates. Checked before rebuilding so a late non-matching
        // response can't drop the mapping behind a popup already on screen.
        let any_stored_match = self
            .active_window()
            .completion_items
            .iter()
            .flatten()
            .any(|candidate| self.completion_item_matches(&candidate.item));
        if !any_stored_match {
            tracing::debug!("No completion items match prefix '{}'", prefix);
            return Ok(());
        }

        // Rebuild popup rows from ALL merged items (not just the new batch),
        // recording which candidate each LSP row came from.
        let all_popup_items = self.build_completion_popup_rows();

        let popup_data =
            crate::app::popup_actions::build_completion_popup_from_items(all_popup_items, 0);
        let accept_hint = self.completion_accept_key_hint();
        let focus_hint = self.popup_focus_key_hint();
        let (popup_bg, popup_border) = {
            let theme = self.theme();
            crate::state::popup_styles(&theme)
        };

        {
            let buffer_id = self.active_buffer();
            let state = self
                .windows
                .get_mut(&self.active_window)
                .map(|w| &mut w.buffers)
                .expect("active window present")
                .get_mut(&buffer_id)
                .unwrap();
            // Convert PopupData to Popup and use show_or_replace to avoid stacking
            let mut popup_obj =
                crate::state::convert_popup_data_to_popup(&popup_data, popup_bg, popup_border);
            popup_obj.accept_key_hint = accept_hint;
            popup_obj.resolver = crate::view::popup::PopupResolver::Completion;
            popup_obj.focus_key_hint = focus_hint;
            state.popups.show_or_replace(popup_obj);
        }

        tracing::info!(
            "Showing completion popup with {} items",
            self.active_window_mut()
                .completion_items
                .as_ref()
                .map_or(0, |i| i.len())
        );

        Ok(())
    }

    /// Handle LSP inline completion response (textDocument/inlineCompletion).
    pub(crate) fn handle_inline_completion_response(
        &mut self,
        request_id: u64,
        items: Vec<lsp_types::InlineCompletionItem>,
    ) {
        use crate::primitives::snippet::expand_snippet;
        use crate::primitives::word_navigation::find_completion_word_start;
        use crate::view::virtual_text::VirtualTextPosition;
        use ratatui::style::{Modifier, Style};

        if self.active_window().pending_inline_completion_request != Some(request_id) {
            tracing::debug!(
                "Ignoring inline completion response for outdated request {}",
                request_id
            );
            return;
        }

        self.active_window_mut().pending_inline_completion_request = None;

        if !self.config.editor.enable_ghost_text {
            self.clear_ghost_text();
            return;
        }

        let (buffer_id, cursor_pos, cursor_count, cursor_collapsed, buffer_len, suggestion_item) = {
            let state = self.active_state();
            let cursor_count = self.active_cursors().count();
            let cursor = self.active_cursors().primary();
            (
                self.active_buffer(),
                cursor.position,
                cursor_count,
                cursor.collapsed(),
                state.buffer.len(),
                items.into_iter().next(),
            )
        };

        if cursor_count != 1 || !cursor_collapsed {
            self.clear_ghost_text();
            return;
        }

        let Some(item) = suggestion_item else {
            self.clear_ghost_text();
            return;
        };

        let lsp_types::InlineCompletionItem {
            insert_text,
            insert_text_format,
            range,
            ..
        } = item;

        let mut suggestion = insert_text;
        if insert_text_format == Some(lsp_types::InsertTextFormat::SNIPPET) {
            suggestion = expand_snippet(&suggestion).text;
        }

        let suggestion = suggestion.lines().next().unwrap_or("").to_string();
        if suggestion.is_empty() {
            self.clear_ghost_text();
            return;
        }

        let prefix = {
            let state = self.active_state_mut();
            if let Some(range) = range {
                let start = state.buffer.line_col_to_position(
                    range.start.line as usize,
                    range.start.character as usize,
                );
                let end = state
                    .buffer
                    .line_col_to_position(range.end.line as usize, range.end.character as usize);
                if cursor_pos >= start && cursor_pos <= end && start < cursor_pos {
                    state.get_text_range(start, cursor_pos)
                } else {
                    let word_start = find_completion_word_start(&state.buffer, cursor_pos);
                    if word_start < cursor_pos {
                        state.get_text_range(word_start, cursor_pos)
                    } else {
                        String::new()
                    }
                }
            } else {
                let word_start = find_completion_word_start(&state.buffer, cursor_pos);
                if word_start < cursor_pos {
                    state.get_text_range(word_start, cursor_pos)
                } else {
                    String::new()
                }
            }
        };

        let prefix_lower = prefix.to_lowercase();
        let suggestion_lower = suggestion.to_lowercase();
        let prefix_char_count = prefix.chars().count();

        let suffix = if prefix.is_empty() {
            suggestion
        } else if suggestion.starts_with(&prefix) || suggestion_lower.starts_with(&prefix_lower) {
            let byte_idx = suggestion
                .char_indices()
                .nth(prefix_char_count)
                .map(|(idx, _)| idx)
                .unwrap_or(suggestion.len());
            suggestion[byte_idx..].to_string()
        } else {
            String::new()
        };

        if suffix.is_empty() || buffer_len == 0 {
            self.clear_ghost_text();
            return;
        }

        let (anchor_pos, position) = if cursor_pos >= buffer_len {
            (buffer_len.saturating_sub(1), VirtualTextPosition::AfterChar)
        } else {
            (cursor_pos, VirtualTextPosition::BeforeChar)
        };

        let style = Style::default()
            .fg(self.theme.read().unwrap().line_number_fg)
            .add_modifier(Modifier::DIM);

        self.clear_ghost_text();
        if let Some(state) = self.active_window_mut().buffers.get_mut(&buffer_id) {
            state.virtual_texts.add_with_id_and_padding(
                anchor_pos,
                suffix.clone(),
                style,
                position,
                100,
                GHOST_TEXT_ID.to_string(),
                false,
            );
            self.active_window_mut().ghost_text_buffer_id = Some(buffer_id);
            self.active_window_mut().ghost_text_completion =
                Some(crate::app::window::InlineCompletionGhostText {
                    buffer_id,
                    cursor_position: cursor_pos,
                    suffix,
                });
        }
    }

    /// Handle LSP go-to-definition response
    pub(crate) fn handle_goto_definition_response(
        &mut self,
        request_id: u64,
        locations: Vec<lsp_types::Location>,
    ) -> AnyhowResult<()> {
        // Check if this is the pending request
        if self.active_window_mut().pending_goto_definition_request != Some(request_id) {
            tracing::debug!(
                "Ignoring go-to-definition response for outdated request {}",
                request_id
            );
            return Ok(());
        }

        self.active_window_mut().pending_goto_definition_request = None;

        if locations.is_empty() {
            let message = self
                .expired_request_message("textDocument/definition")
                .unwrap_or_else(|| t!("lsp.no_definition").to_string());
            self.active_window_mut().status_message = Some(message);
            return Ok(());
        }

        // For now, just jump to the first location
        let location = &locations[0];

        // Some servers point definitions at documents that have no
        // on-disk source: slangd sends `slang-synth://core/core.builtin`
        // for a builtin like `float3`, jdtls sends `jdt://…` for
        // class-file contents, and so on. `open_lsp_uri_target` would
        // decode those to nothing and surface the opaque "URI is not a
        // file path" error with no log trail.
        if let Some(scheme) = uri_scheme(&location.uri)
            .map(str::to_string)
            .filter(|s| s != "file")
        {
            let uri = location.uri.as_str().to_string();
            let line = location.range.start.line;
            let character = location.range.start.character;

            // If a plugin claimed this scheme (via `registerLspUriScheme`),
            // hand the target off through the `lsp_open_external_uri` hook so
            // it can fetch and open the synthetic document itself — e.g. the
            // slang plugin dumps the builtin module with
            // `slangd --print-builtin-module`. The core stays scheme-agnostic.
            if self.lsp_uri_schemes.contains(&scheme) {
                let language = self.active_state().language.clone();
                let server_name = self
                    .lsp()
                    .and_then(|lsp| lsp.server_names_for_language(&language).into_iter().next())
                    .unwrap_or_default();
                tracing::info!(
                    "Go-to-definition target '{}' handled by plugin for scheme '{}'",
                    uri,
                    scheme
                );
                self.plugin_manager.read().unwrap().run_hook(
                    "lsp_open_external_uri",
                    crate::services::plugins::hooks::HookArgs::LspOpenExternalUri {
                        uri,
                        scheme,
                        line,
                        character,
                        language,
                        server_name,
                    },
                );
                return Ok(());
            }

            // No provider: log a warning and show a message that names the
            // target so the outcome is understandable rather than looking
            // like a bug.
            tracing::warn!(
                "Go-to-definition target is a non-file URI '{}'; no local source to open",
                uri
            );
            self.set_status_message(t!("lsp.definition_external_uri", uri = &uri).to_string());
            return Ok(());
        }

        // Resolve the URI to a buffer. `open_lsp_uri_target` handles
        // all three cases: host file under the workspace mount,
        // container-only file fetched via `docker exec cat`, and
        // unreachable (no file at the host path AND container fetch
        // failed). The last case becomes a user-visible status
        // message instead of a phantom empty buffer.
        let wire = crate::app::types::LspUri::from_wire(location.uri.clone());
        let buffer_id = match self.open_lsp_uri_target(&wire) {
            Ok(id) => id,
            Err(e) => {
                if let Some(confirmation) =
                    e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                {
                    self.start_large_file_encoding_confirmation(confirmation);
                } else {
                    self.set_status_message(
                        t!("file.error_opening", error = e.to_string()).to_string(),
                    );
                }
                return Ok(());
            }
        };

        // Move cursor to the definition position. The buffer's
        // `file_path` is the *destination* path — the host path on a
        // bind-mounted file, the container path on a fetched one —
        // so we read it back for the status message rather than
        // formatting the original wire URI.
        let line = location.range.start.line as usize;
        let character = location.range.start.character as usize;
        let position = self
            .buffers()
            .get(&buffer_id)
            .map(|state| state.buffer.line_col_to_position(line, character));

        if let Some(position) = position {
            let (cursor_id, old_position, old_anchor, old_sticky_column) = {
                let cursors = self.active_cursors();
                let primary = cursors.primary();
                (
                    cursors.primary_id(),
                    primary.position,
                    primary.anchor,
                    primary.sticky_column,
                )
            };
            let event = crate::model::event::Event::MoveCursor {
                cursor_id,
                old_position,
                new_position: position,
                old_anchor,
                new_anchor: None,
                old_sticky_column,
                new_sticky_column: None,
            };

            let split_id = self.effective_active_split();
            self.active_window_mut()
                .apply_event_to_buffer(buffer_id, split_id, &event);
            // Without this the cursor lands at the definition but the
            // viewport never scrolls when the target file is already
            // open (#1689).
            self.active_window_mut()
                .ensure_active_cursor_visible_for_navigation(true);
        }

        let display_path = self
            .buffers()
            .get(&buffer_id)
            .and_then(|s| s.buffer.file_path().map(|p| p.display().to_string()))
            .unwrap_or_default();
        self.active_window_mut().status_message = Some(
            t!(
                "lsp.jumped_to_definition",
                path = display_path,
                line = line + 1
            )
            .to_string(),
        );

        Ok(())
    }

    /// Dispatch an exclusive LSP feature request to the first handle that allows the feature.
    ///
    /// Ensures all handles receive didOpen first, then calls the closure with the first
    /// handle matching the feature filter. For features like hover, definition, rename, etc.
    pub(crate) fn with_lsp_for_buffer<F, R>(
        &mut self,
        buffer_id: BufferId,
        feature: LspFeature,
        f: F,
    ) -> Option<R>
    where
        F: FnOnce(&LspHandle, &crate::app::types::LspUri, &str) -> R,
    {
        use crate::services::lsp::manager::LspSpawnResult;

        let (uri, language, file_path) = {
            let metadata = self.active_window().buffer_metadata.get(&buffer_id)?;
            if !metadata.lsp_enabled {
                return None;
            }
            let uri = metadata.file_uri()?.clone();
            let file_path = metadata.file_path().cloned();
            let language = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)?
                .language
                .clone();
            (uri, language, file_path)
        };

        let lsp = self.lsp_mut()?;
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return None;
        }

        // Ensure didOpen is sent to all handles
        self.ensure_did_open_all(buffer_id, &uri, &language)?;

        // Dispatch to the first handle that allows this feature
        let lsp = self.lsp_mut()?;
        let sh = lsp.handle_for_feature_mut(&language, feature)?;
        Some(f(&sh.handle, &uri, &language))
    }

    /// Dispatch an inline-completion request to the first completion server
    /// that explicitly advertised `textDocument/inlineCompletion`.
    pub(crate) fn with_lsp_for_buffer_inline_completion<F, R>(
        &mut self,
        buffer_id: BufferId,
        f: F,
    ) -> Option<R>
    where
        F: FnOnce(&LspHandle, &crate::app::types::LspUri, &str) -> R,
    {
        use crate::services::lsp::manager::LspSpawnResult;

        let (uri, language, file_path) = {
            let metadata = self.active_window().buffer_metadata.get(&buffer_id)?;
            if !metadata.lsp_enabled {
                return None;
            }
            let uri = metadata.file_uri()?.clone();
            let file_path = metadata.file_path().cloned();
            let language = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)?
                .language
                .clone();
            (uri, language, file_path)
        };

        let lsp = self.lsp_mut()?;
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return None;
        }

        self.ensure_did_open_all(buffer_id, &uri, &language)?;

        let lsp = self.lsp_mut()?;
        let sh = lsp.handle_for_inline_completion_mut(&language)?;
        Some(f(&sh.handle, &uri, &language))
    }

    /// Dispatch a merged LSP feature request to all handles that allow the feature.
    ///
    /// Ensures all handles receive didOpen first, then calls the closure for each
    /// handle matching the feature filter, collecting all results. For features like
    /// completion, code actions, diagnostics, etc.
    pub(crate) fn with_all_lsp_for_buffer_feature<F, R>(
        &mut self,
        buffer_id: BufferId,
        feature: LspFeature,
        f: F,
    ) -> Vec<R>
    where
        F: Fn(&LspHandle, &crate::app::types::LspUri, &str) -> R,
    {
        use crate::services::lsp::manager::LspSpawnResult;

        let (uri, language, file_path) = match (|| {
            let metadata = self.active_window().buffer_metadata.get(&buffer_id)?;
            if !metadata.lsp_enabled {
                return None;
            }
            let uri = metadata.file_uri()?.clone();
            let file_path = metadata.file_path().cloned();
            let language = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)?
                .language
                .clone();
            Some((uri, language, file_path))
        })() {
            Some(v) => v,
            None => return Vec::new(),
        };

        let lsp = match self.lsp_mut() {
            Some(l) => l,
            None => return Vec::new(),
        };
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return Vec::new();
        }

        // Ensure didOpen is sent to all handles
        if self
            .ensure_did_open_all(buffer_id, &uri, &language)
            .is_none()
        {
            return Vec::new();
        }

        // Dispatch to all handles that allow this feature
        let lsp = match self.lsp_mut() {
            Some(l) => l,
            None => return Vec::new(),
        };
        lsp.handles_for_feature_mut(&language, feature)
            .into_iter()
            .map(|sh| f(&sh.handle, &uri, &language))
            .collect()
    }

    /// Like `with_all_lsp_for_buffer_feature`, but also passes the server name
    /// to the closure for attribution purposes.
    pub(crate) fn with_all_lsp_for_buffer_feature_named<F, R>(
        &mut self,
        buffer_id: BufferId,
        feature: LspFeature,
        f: F,
    ) -> Vec<R>
    where
        F: Fn(&LspHandle, &crate::app::types::LspUri, &str, &str) -> R,
    {
        use crate::services::lsp::manager::LspSpawnResult;

        let (uri, language, file_path) = match (|| {
            let metadata = self.active_window().buffer_metadata.get(&buffer_id)?;
            if !metadata.lsp_enabled {
                return None;
            }
            let uri = metadata.file_uri()?.clone();
            let file_path = metadata.file_path().cloned();
            let language = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)?
                .language
                .clone();
            Some((uri, language, file_path))
        })() {
            Some(v) => v,
            None => return Vec::new(),
        };

        let lsp = match self.lsp_mut() {
            Some(l) => l,
            None => return Vec::new(),
        };
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return Vec::new();
        }

        if self
            .ensure_did_open_all(buffer_id, &uri, &language)
            .is_none()
        {
            return Vec::new();
        }

        let lsp = match self.lsp_mut() {
            Some(l) => l,
            None => return Vec::new(),
        };
        lsp.handles_for_feature_mut(&language, feature)
            .into_iter()
            .map(|sh| f(&sh.handle, &uri, &language, &sh.name))
            .collect()
    }

    /// Ensure didOpen has been sent to all handles for the given buffer's language.
    /// Returns Some(()) on success, None if we can't access required state.
    fn ensure_did_open_all(
        &mut self,
        buffer_id: BufferId,
        uri: &crate::app::types::LspUri,
        language: &str,
    ) -> Option<()> {
        let workspace_synced = self.active_window().lsp_synced_by_server(buffer_id);
        let lsp = self.lsp_mut()?;
        let handles: Vec<(u64, bool)> = lsp
            .get_handles(language)
            .iter()
            .map(|sh| (sh.handle.id(), sh.told_from_here(workspace_synced)))
            .collect();

        // A workspace server opened the document with its own servers
        // already, so those are recorded as opened without being opened from
        // here. Only those, though: recording one of this editor's own that
        // way leaves the document invisible to it for good — the client
        // discards every later change for a document it was never told
        // about, and nothing clears the record to try again (#3970).
        let (needs_open, theirs): (Vec<u64>, Vec<u64>) = {
            let metadata = self.active_window().buffer_metadata.get(&buffer_id)?;
            let (ours, theirs): (Vec<_>, Vec<_>) = handles
                .into_iter()
                .filter(|(id, _)| !metadata.lsp_opened_with.contains(id))
                .partition(|(_, told_from_here)| *told_from_here);
            let ids = |hs: Vec<(u64, bool)>| hs.into_iter().map(|(id, _)| id).collect();
            (ids(ours), ids(theirs))
        };
        if !theirs.is_empty() {
            let metadata = self
                .active_window_mut()
                .buffer_metadata
                .get_mut(&buffer_id)?;
            metadata.lsp_opened_with.extend(theirs);
        }
        if needs_open.is_empty() {
            return Some(());
        }

        let text = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)?
            .buffer
            .to_string()?;
        let active_id = self.active_window.clone();
        let __win = self.windows.get_mut(&active_id)?;
        let lsp = &mut __win.lsp;
        for sh in lsp.get_handles_mut(language) {
            if needs_open.contains(&sh.handle.id()) {
                if let Err(e) =
                    sh.handle
                        .did_open(uri.as_uri().clone(), text.clone(), language.to_string())
                {
                    tracing::warn!("Failed to send didOpen to '{}': {}", sh.name, e);
                    continue;
                }
                let metadata = __win.buffer_metadata.get_mut(&buffer_id)?;
                metadata.lsp_opened_with.insert(sh.handle.id());
                tracing::debug!(
                    "Sent didOpen for {} to LSP handle '{}' (language: {})",
                    uri.as_str(),
                    sh.name,
                    language
                );
            }
        }

        Some(())
    }

    /// Request LSP completion at current cursor position.
    /// Sends completion requests to all eligible servers for merged results.
    pub(crate) fn request_completion(&mut self) {
        // A new completion request starts a fresh batch. Cancel any
        // previous in-flight completion requests so their late responses
        // are ignored (handle_completion_response drops responses whose
        // request_id isn't in pending_completion_requests), and drop any
        // leftover items from a previous popup that was closed via the
        // "pass-through" path (hide_popup() without handle_popup_cancel,
        // e.g. Enter or a non-word character while the popup was open).
        // Without this, the new response would be merged into the stale
        // items by `handle_completion_response`'s extend branch, leading
        // to duplicate / stale entries in the rendered popup — see the
        // regression test in
        // crates/fresh-editor/tests/e2e/lsp_completion_duplicate_entries_1514.rs
        // and sinelaw/fresh#1514.
        if !self.active_window().pending_completion_requests.is_empty() {
            let ids: Vec<u64> = self
                .active_window_mut()
                .pending_completion_requests
                .drain()
                .map(|(request_id, _server)| request_id)
                .collect();
            for request_id in ids {
                tracing::debug!(
                    "Canceling previous pending LSP completion request {}",
                    request_id
                );
                self.active_window_mut().send_lsp_cancel_request(request_id);
            }
        }
        self.active_window_mut().clear_completion_items();

        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let state = self.active_state();

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
        let buffer_id = self.active_buffer();

        // Pre-allocate request IDs for all eligible servers
        let base_request_id = self.active_window_mut().next_lsp_request_id;
        // Use an atomic counter in the closure
        let counter = std::sync::atomic::AtomicU64::new(0);

        let results = self.with_all_lsp_for_buffer_feature(
            buffer_id,
            LspFeature::Completion,
            |handle, uri, _language| {
                let idx = counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let request_id = base_request_id + idx;
                let result = handle.completion(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                );
                if result.is_ok() {
                    tracing::info!(
                        "Requested completion at {}:{}:{} (request_id={})",
                        uri.as_str(),
                        line,
                        character,
                        request_id
                    );
                }
                (request_id, handle.id(), result.is_ok())
            },
        );

        // Remember which server each request went to: its response's
        // candidates can only be resolved against that same server.
        let mut sent_ids = Vec::new();
        for (request_id, server, ok) in &results {
            if *ok {
                sent_ids.push((*request_id, *server));
            }
        }
        // Advance the ID counter past all allocated IDs
        self.active_window_mut().next_lsp_request_id = base_request_id + results.len() as u64;

        if !sent_ids.is_empty() {
            self.active_window_mut()
                .pending_completion_requests
                .extend(sent_ids);
        } else {
            // No LSP servers available — show buffer-word completions as popup.
            self.show_buffer_word_completion_popup();
        }
    }

    /// Show a completion popup with buffer-word results only (no LSP).
    ///
    /// Called when no LSP servers are available for the current buffer.
    fn show_buffer_word_completion_popup(&mut self) {
        // Goes through the shared row builder so the popup-row → LSP-item
        // mapping is reset (to "no LSP rows") by the same code that fills
        // it — no separate place to forget.
        let items = self.build_completion_popup_rows();
        if items.is_empty() {
            return;
        }

        let popup_data = crate::app::popup_actions::build_completion_popup_from_items(items, 0);
        let accept_hint = self.completion_accept_key_hint();
        let focus_hint = self.popup_focus_key_hint();
        let (popup_bg, popup_border) = {
            let theme = self.theme();
            crate::state::popup_styles(&theme)
        };

        let buffer_id = self.active_buffer();
        let state = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&buffer_id)
            .unwrap();
        let mut popup_obj =
            crate::state::convert_popup_data_to_popup(&popup_data, popup_bg, popup_border);
        popup_obj.accept_key_hint = accept_hint;
        popup_obj.resolver = crate::view::popup::PopupResolver::Completion;
        popup_obj.focus_key_hint = focus_hint;
        state.popups.show_or_replace(popup_obj);
    }

    /// Check if the inserted character should trigger completion
    /// and if so, request completion automatically (possibly after a delay).
    ///
    /// Triggers when either automatic popup completions or ghost text are
    /// enabled. Then:
    /// 1. Trigger characters (like `.`, `::`, etc.): immediate if suggest_on_trigger_characters is enabled
    /// 2. Word characters: delayed by quick_suggestions_delay_ms if quick_suggestions is enabled
    ///
    /// This provides VS Code-like behavior where suggestions appear while typing,
    /// with debouncing to avoid spamming the LSP server.
    pub(crate) fn maybe_trigger_completion(&mut self, c: char) {
        let auto_show_popup = self.config.editor.completion_popup_auto_show;
        let auto_show_ghost_text = self.config.editor.enable_ghost_text;
        if !auto_show_popup && !auto_show_ghost_text {
            return;
        }

        // Get the active buffer's language
        let language = self.active_state().language.clone();

        // Check if this character is a trigger character for this language
        let is_lsp_trigger = self
            .lsp()
            .as_ref()
            .map(|lsp| lsp.is_completion_trigger_char(c, &language))
            .unwrap_or(false);

        // Check if quick suggestions is enabled and this is a word character
        let quick_suggestions_enabled = self.config.editor.quick_suggestions;
        let suggest_on_trigger_chars = self.config.editor.suggest_on_trigger_characters;
        let is_word_char = c.is_alphanumeric() || c == '_';

        // Case 1: Trigger character - immediate trigger (bypasses delay)
        if is_lsp_trigger && suggest_on_trigger_chars {
            tracing::debug!(
                "Trigger character '{}' immediately triggers completion for language {}",
                c,
                language
            );
            // Cancel any pending scheduled trigger
            self.active_window_mut().scheduled_completion_trigger = None;
            if auto_show_popup {
                self.request_completion();
            }
            if auto_show_ghost_text {
                if let Err(err) = self.request_inline_completion_automatic() {
                    tracing::debug!("Failed to request inline completion: {err}");
                }
            }
            return;
        }

        // Case 2: Word character with quick suggestions - schedule delayed trigger
        if quick_suggestions_enabled && is_word_char {
            let delay_ms = self.config.editor.quick_suggestions_delay_ms;
            let trigger_time = Instant::now() + Duration::from_millis(delay_ms);

            tracing::debug!(
                "Scheduling completion trigger in {}ms for language {} (char '{}')",
                delay_ms,
                language,
                c
            );

            // Schedule (or reschedule) the completion trigger
            // This effectively debounces - each keystroke resets the timer
            self.active_window_mut().scheduled_completion_trigger = Some(trigger_time);
        } else {
            // Non-word, non-trigger character (space, punctuation, etc.) —
            // cancel any pending scheduled trigger so a stale timer from the
            // previous word doesn't fire at the wrong cursor position.
            self.active_window_mut().scheduled_completion_trigger = None;
        }
    }

    /// Request LSP go-to-definition at current cursor position
    pub(crate) fn request_goto_definition(&mut self) -> AnyhowResult<()> {
        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let state = self.active_state();

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
        let buffer_id = self.active_buffer();
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(
                buffer_id,
                LspFeature::Definition,
                |handle, uri, _language| {
                    let result = handle.goto_definition(
                        request_id,
                        uri.as_uri().clone(),
                        line as u32,
                        character as u32,
                    );
                    if result.is_ok() {
                        tracing::info!(
                            "Requested go-to-definition at {}:{}:{}",
                            uri.as_str(),
                            line,
                            character
                        );
                    }
                    result.is_ok()
                },
            )
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut().pending_goto_definition_request = Some(request_id);
        }

        Ok(())
    }

    /// Request LSP hover documentation at current cursor position
    pub fn request_hover(&mut self) -> AnyhowResult<()> {
        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let state = self.active_state();

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);

        // Debug: Log the position conversion details
        if let Some(pos) = state.buffer.offset_to_position(cursor_pos) {
            tracing::debug!(
                "Hover request: cursor_byte={}, line={}, byte_col={}, utf16_col={}",
                cursor_pos,
                pos.line,
                pos.column,
                character
            );
        }

        let buffer_id = self.active_buffer();

        // Fan out to every capable server so non-null hovers can be merged
        // (a first server returning null must not hide a second server's
        // hover — sinelaw/fresh#2635). Pre-allocate ids and advance the
        // counter past all of them.
        let base_request_id = self.active_window_mut().next_lsp_request_id;
        let counter = std::sync::atomic::AtomicU64::new(0);

        let results = self.with_all_lsp_for_buffer_feature(
            buffer_id,
            LspFeature::Hover,
            |handle, uri, _language| {
                let idx = counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let request_id = base_request_id + idx;
                let result = handle.hover(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                );
                if result.is_ok() {
                    tracing::info!(
                        "Requested hover at {}:{}:{} (request_id={}, byte_pos={})",
                        uri.as_str(),
                        line,
                        character,
                        request_id,
                        cursor_pos
                    );
                }
                (request_id, result.is_ok())
            },
        );

        let sent_ids: Vec<u64> = results
            .iter()
            .filter_map(|(id, ok)| ok.then_some(*id))
            .collect();
        self.active_window_mut().next_lsp_request_id = base_request_id + results.len() as u64;

        if !sent_ids.is_empty() {
            self.active_window_mut().hover.record_requests(
                &sent_ids,
                line as u32,
                character as u32,
                None,
            );
        }

        // No server took it because the buffer's server has not finished
        // starting: keep the request, and `replay_deferred_hover` asks again
        // once it has, rather than the key press doing nothing.
        let language = self.active_state().language.clone();
        let waiting = results.is_empty()
            && self
                .lsp()
                .is_some_and(|lsp| lsp.has_initializing_handle(&language, LspFeature::Hover));
        self.active_window_mut()
            .hover
            .set_deferred(waiting.then_some((buffer_id, cursor_pos)));

        Ok(())
    }

    /// Re-issue a keyboard hover that was asked for before `language`'s
    /// server finished initializing (see `request_hover`). Dropped instead
    /// if the user has since moved the cursor or switched buffers: the
    /// hover would answer a question no longer being asked.
    pub(crate) fn replay_deferred_hover(&mut self, language: &str) {
        let Some((buffer_id, byte)) = self.active_window().hover.deferred() else {
            return;
        };
        match self.buffers().get(&buffer_id) {
            // Waiting on another language's server.
            Some(state) if state.language != language => return,
            Some(_) => {}
            None => {
                self.active_window_mut().hover.set_deferred(None);
                return;
            }
        }
        self.active_window_mut().hover.set_deferred(None);
        if self.active_buffer() != buffer_id || self.active_cursors().primary().position != byte {
            return;
        }
        if let Err(e) = self.request_hover() {
            tracing::debug!("Deferred hover request failed: {}", e);
        }
    }

    /// Request LSP hover documentation at a specific byte position
    /// Used for mouse-triggered hover
    /// Returns `Ok(true)` if the request was dispatched, `Ok(false)` if no
    /// eligible server was available (e.g. not yet initialized).
    /// The card is placed at `screen` and owned by the pointer.
    pub(crate) fn request_hover_at_position(
        &mut self,
        byte_pos: usize,
        buffer_id: BufferId,
        screen: (u16, u16),
    ) -> AnyhowResult<bool> {
        // Resolve against the buffer the pointer is over — not necessarily the
        // active one. Hovering a non-active split (or a virtual UI buffer with
        // no language server, like the Search/Replace panel) must query that
        // buffer, so the hover card never leaks in from the active buffer
        // (#2572). A virtual buffer has no `file_uri`, so `with_lsp_for_buffer`
        // below returns `None` and nothing pops up.
        let Some(state) = self.buffers().get(&buffer_id) else {
            return Ok(false);
        };

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(byte_pos);

        // Debug: Log the position conversion details
        if let Some(pos) = state.buffer.offset_to_position(byte_pos) {
            tracing::trace!(
                "Mouse hover request: byte_pos={}, line={}, byte_col={}, utf16_col={}",
                byte_pos,
                pos.line,
                pos.column,
                character
            );
        }

        // Fan out to every capable server (see `request_hover`). Query the
        // buffer the pointer is over (the `buffer_id` argument), not the active
        // buffer, so the hover card never leaks in from another buffer (#2572).
        // (Reassigning `buffer_id` to `self.active_buffer()` here was the source
        // of that leak.)
        let base_request_id = self.active_window_mut().next_lsp_request_id;
        let counter = std::sync::atomic::AtomicU64::new(0);

        let results = self.with_all_lsp_for_buffer_feature(
            buffer_id,
            LspFeature::Hover,
            |handle, uri, _language| {
                let idx = counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let request_id = base_request_id + idx;
                let result = handle.hover(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                );
                if result.is_ok() {
                    tracing::trace!(
                        "Mouse hover requested at {}:{}:{} (request_id={}, byte_pos={})",
                        uri.as_str(),
                        line,
                        character,
                        request_id,
                        byte_pos
                    );
                }
                (request_id, result.is_ok())
            },
        );

        let sent_ids: Vec<u64> = results
            .iter()
            .filter_map(|(id, ok)| ok.then_some(*id))
            .collect();
        self.active_window_mut().next_lsp_request_id = base_request_id + results.len() as u64;

        if !sent_ids.is_empty() {
            self.active_window_mut().hover.record_requests(
                &sent_ids,
                line as u32,
                character as u32,
                Some(screen),
            );
        }

        Ok(!sent_ids.is_empty())
    }

    /// Handle hover response from LSP
    pub(crate) fn handle_hover_response(
        &mut self,
        request_id: u64,
        contents: String,
        is_markdown: bool,
        range: Option<((u32, u32), (u32, u32))>,
    ) {
        // Check if this response belongs to the current in-flight batch.
        // Hover fans out to every capable server, so several responses may
        // arrive for one batch; `claim_pending` returns the batch position
        // (kept until the last response is claimed) for diagnostic
        // correlation, and `None` for stale responses.
        let Some(position) = self.active_window_mut().hover.claim_pending(request_id) else {
            tracing::debug!("Ignoring stale hover response: {}", request_id);
            return;
        };

        // A hover request may have been in flight when the user opened the
        // status-bar LSP status popup. Don't show the hover card on top of it.
        if self.is_lsp_status_popup_open() {
            tracing::debug!("Suppressing hover response: LSP status popup is open");
            self.active_window_mut().hover.set_symbol_range(None);
            return;
        }

        // Accumulate this server's non-null contribution. Null / empty hovers
        // (already normalized in `parse_hover_response`) are dropped here so a
        // server that returns null cannot suppress another server's hover
        // (sinelaw/fresh#2635).
        if !contents.is_empty() {
            tracing::debug!(
                "LSP hover content (markdown={}, request_id={}):\n{}",
                is_markdown,
                request_id,
                contents
            );
            self.active_window_mut()
                .hover
                .push_payload(crate::app::hover::HoverPayload {
                    contents,
                    is_markdown,
                    range,
                    server_name: None,
                });
        }

        let all_in = self.active_window().hover.pending_is_empty();
        let accumulated_empty = self.active_window().hover.accumulated().is_empty();

        // Gather any diagnostics whose range overlaps the hover position so
        // they can be fused into the top of the hover card. Without this the
        // user has to leave hover and go chase the error elsewhere in the UI
        // even though the cursor is already on the offending symbol.
        let diagnostic_lines = self.compose_hover_diagnostic_lines(position);

        if all_in && accumulated_empty && diagnostic_lines.is_empty() {
            // Every capable server answered and none returned a hover, and
            // there are no overlapping diagnostics — report "no hover" exactly
            // once (only fires on the final response of the batch).
            // Keyboard only: a resting pointer would flood the status bar.
            let from_pointer = self.active_window().hover.batch_screen_position().is_some();
            if !from_pointer {
                let message = self
                    .expired_request_message("textDocument/hover")
                    .unwrap_or_else(|| t!("lsp.no_hover").to_string());
                self.set_status_message(message);
            }
            self.active_window_mut().hover.set_symbol_range(None);
            // The resting pointer found nothing to hover, so the card it
            // opened earlier is stale and comes down (#3733).
            let ms = &self.active_window().mouse_state;
            let still_resting = ms.lsp_hover_request_sent && ms.lsp_hover_state.is_some();
            if from_pointer && still_resting && self.pointer_hover_card_showing() {
                self.dismiss_transient_popups();
            }
            return;
        }

        if accumulated_empty && !all_in {
            // No hover content yet and more servers are still outstanding —
            // wait for them rather than flashing a diagnostics-only or empty
            // popup that a later non-null hover would immediately replace.
            return;
        }

        // Rebuild the popup from ALL accumulated payloads. This runs on every
        // response that has (or follows) content, so the card grows as
        // additional servers answer.
        let payloads: Vec<crate::app::hover::HoverPayload> =
            self.active_window().hover.accumulated().to_vec();

        // Symbol range/overlay: use the FIRST payload that carries a range.
        // Because we always scan the whole accumulator, a range set by an
        // earlier server is never clobbered by a later rangeless server's
        // word-boundary fallback.
        let first_range = payloads.iter().find_map(|p| p.range);
        if let Some(((start_line, start_char), (end_line, end_char))) = first_range {
            let state = self.active_state();
            let start_byte = state
                .buffer
                .lsp_position_to_byte(start_line as usize, start_char as usize);
            let end_byte = state
                .buffer
                .lsp_position_to_byte(end_line as usize, end_char as usize);
            self.active_window_mut()
                .hover
                .set_symbol_range(Some((start_byte, end_byte)));
            tracing::debug!(
                "Hover symbol range: {}..{} (LSP {}:{}..{}:{})",
                start_byte,
                end_byte,
                start_line,
                start_char,
                end_line,
                end_char
            );

            // Remove previous hover overlay if any
            if let Some(old_handle) = self.active_window_mut().hover.take_symbol_overlay() {
                let remove_event = crate::model::event::Event::RemoveOverlay { handle: old_handle };
                self.apply_event_to_active_buffer(&remove_event);
            }

            // Add an overlay to highlight the hovered symbol and remember its
            // handle so it can be removed when the hover is dismissed. The
            // handle comes straight from the add — recovering it via
            // `overlays.all().last()` would grab whichever overlay happens to
            // sit at the end of an unordered set (an error diagnostic, say),
            // so dismissing the hover would then remove that one (#2601).
            let handle = self.add_overlay(
                None,
                start_byte..end_byte,
                crate::model::event::OverlayFace::Background {
                    color: (80, 80, 120), // Subtle highlight for hovered symbol
                },
                90, // Below rename (100) but above syntax (lower)
                None,
            );
            self.active_window_mut().hover.set_symbol_overlay(handle);
        } else {
            // No range provided by LSP - compute word boundaries at hover position
            // This prevents the popup from following the mouse within the same word
            let computed_range = if let Some((hover_byte_pos, _, _, _, hover_buf)) =
                self.active_window_mut().mouse_state.lsp_hover_state
            {
                // Compute word boundaries in the buffer the pointer is over —
                // the same buffer the hover request targeted — not the active
                // one (#2572).
                let state = self
                    .buffers()
                    .get(&hover_buf)
                    .unwrap_or(self.active_state());
                let start_byte = find_word_start(&state.buffer, hover_byte_pos);
                let end_byte = find_word_end(&state.buffer, hover_byte_pos);
                if start_byte < end_byte {
                    tracing::debug!(
                        "Hover symbol range (computed from word boundaries): {}..{}",
                        start_byte,
                        end_byte
                    );
                    Some((start_byte, end_byte))
                } else {
                    None
                }
            } else {
                None
            };
            self.active_window_mut()
                .hover
                .set_symbol_range(computed_range);
        }

        // Create a popup with the merged hover contents.
        //
        // When a diagnostic overlaps the hover position, we pre-style its
        // lines (severity-colored header + plain message) and concatenate
        // with the parsed hover body into a single `PopupContent::Markdown`
        // vector. This avoids the previous approach of injecting a
        // `**bold**` heading and a `---` horizontal rule into the markdown
        // input — which rendered as uncolored bold text + a thick 40-cell
        // divider with blank-line padding, wasting vertical space and
        // losing the "this is an error" visual signal.
        //
        // Multiple servers' hover bodies are joined with the same one-row
        // separator used between diagnostics and hover.
        use crate::view::markdown::{parse_markdown, StyledLine};
        use crate::view::popup::{Popup, PopupContent, PopupPosition};
        use ratatui::style::Style;
        use unicode_width::UnicodeWidthStr;

        let is_markdown = payloads.iter().any(|p| p.is_markdown);

        // Build one styled block per non-empty payload.
        let mut bodies: Vec<Vec<StyledLine>> = Vec::new();
        for payload in &payloads {
            if payload.contents.is_empty() {
                continue;
            }
            let lines: Vec<StyledLine> = if payload.is_markdown {
                parse_markdown(
                    &payload.contents,
                    &self.theme.read().unwrap(),
                    Some(&self.grammar_registry),
                )
            } else {
                payload
                    .contents
                    .lines()
                    .map(|s| {
                        let mut sl = StyledLine::new();
                        sl.push(
                            s.to_string(),
                            Style::default()
                                .theme_fg(&self.theme.read().unwrap(), "ui.popup_text_fg"),
                        );
                        sl
                    })
                    .collect()
            };
            if !lines.is_empty() {
                bodies.push(lines);
            }
        }

        // One-row separator between sections (diagnostics ↔ hover, and hover ↔
        // hover when more than one server answered). Compact — no blank
        // padding, no 40-cell dash run; popup border color so it reads as
        // "same card, new section."
        let make_separator = || {
            let mut sep = StyledLine::new();
            sep.push(
                "─".repeat(12),
                Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_border_fg"),
            );
            sep
        };

        let has_diagnostic = !diagnostic_lines.is_empty();
        let mut all_lines: Vec<StyledLine> = Vec::new();
        all_lines.extend(diagnostic_lines);
        let mut need_separator = has_diagnostic;
        for body in bodies {
            if need_separator {
                all_lines.push(make_separator());
            }
            all_lines.extend(body);
            need_separator = true;
        }

        // Drop trailing empty lines that some markdown payloads carry.
        while all_lines
            .last()
            .map(|l| l.spans.iter().all(|s| s.text.trim().is_empty()))
            .unwrap_or(false)
        {
            all_lines.pop();
        }

        // Fit width to content so short hovers stop rendering in an 80-col
        // card with half the width empty. Measured as the widest styled
        // line (display cells, not bytes), plus 4 for borders + padding,
        // clamped to [30, 80]. Height stays dynamic on terminal size.
        let content_width: usize = all_lines
            .iter()
            .map(|l| {
                l.spans
                    .iter()
                    .map(|s| UnicodeWidthStr::width(s.text.as_str()))
                    .sum::<usize>()
            })
            .max()
            .unwrap_or(0);
        let popup_width = (content_width as u16 + 4).clamp(30, 80);
        let dynamic_height = (self.terminal_height * 60 / 100).clamp(15, 40);

        // Construct the popup with the fused content.
        let mut popup = Popup::text(Vec::new(), &self.theme.read().unwrap());
        popup.content = PopupContent::Markdown(all_lines);
        popup.title = Some(t!("lsp.popup_hover").to_string());
        popup.transient = true;
        // Placed by the answering batch's origin, not the latest request.
        popup.position = if let Some((x, y)) = self.active_window().hover.batch_screen_position() {
            PopupPosition::Fixed { x, y: y + 1 }
        } else {
            PopupPosition::BelowCursor
        };
        popup.width = popup_width;
        popup.max_height = dynamic_height;
        popup.border_style =
            Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_border_fg");
        popup.background_style =
            Style::default().theme_bg(&self.theme.read().unwrap(), "ui.popup_bg");
        popup.focus_key_hint = self.popup_focus_key_hint();

        // Show the popup. Replace any existing transient (hover/signature)
        // popup so successive hovers don't pile up on the popup stack —
        // the user expects exactly one hover card on screen at a time.
        let __buffer_id = self.active_buffer();
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
        {
            while state.popups.top().is_some_and(|p| p.transient) {
                state.popups.hide();
            }
            state.popups.show(popup);
            tracing::info!("Showing hover popup (markdown={})", is_markdown);
        }
        // A new card must not inherit the previous one's grace deadline.
        self.active_window_mut().mouse_state.hover_dismiss_at = None;

        // Mark hover request as sent to prevent duplicate popups during race conditions
        // (e.g., when mouse moves while a hover response is pending)
        self.active_window_mut().mouse_state.lsp_hover_request_sent = true;
    }

    /// Pre-style any diagnostics overlapping the hover position into lines
    /// ready to stack into the hover popup. Each diagnostic yields two or
    /// more styled lines:
    ///   1. severity marker + label in `diagnostic_*_fg`, followed by
    ///      `  (source)` dimmed — italic on theme-default foreground,
    ///   2. one styled line per message line, in `popup_text_fg`.
    ///
    /// Multiple overlapping diagnostics are separated by a blank line.
    /// Returns an empty vec when there are no overlapping diagnostics,
    /// or no buffer/URI resolves.
    fn compose_hover_diagnostic_lines(
        &self,
        lsp_pos: (u32, u32),
    ) -> Vec<crate::view::markdown::StyledLine> {
        use crate::view::markdown::StyledLine;
        use lsp_types::DiagnosticSeverity;
        use ratatui::style::{Modifier, Style};

        let buffer_id = self.active_buffer();
        let Some(metadata) = self.active_window().buffer_metadata.get(&buffer_id) else {
            return Vec::new();
        };
        let Some(uri) = metadata.file_uri() else {
            return Vec::new();
        };
        let Some(diagnostics) = self.get_stored_diagnostics().get(uri.as_str()) else {
            return Vec::new();
        };

        let (hover_line, hover_char) = lsp_pos;
        let overlapping: Vec<&lsp_types::Diagnostic> = diagnostics
            .iter()
            .filter(|d| lsp_range_contains(&d.range, hover_line, hover_char))
            .collect();

        if overlapping.is_empty() {
            return Vec::new();
        }

        let mut out: Vec<StyledLine> = Vec::new();
        for (idx, diag) in overlapping.iter().enumerate() {
            if idx > 0 {
                out.push(StyledLine::new());
            }

            let (label, marker, severity_color) = match diag.severity {
                Some(DiagnosticSeverity::ERROR) => {
                    ("Error", "✖", self.theme.read().unwrap().diagnostic_error_fg)
                }
                Some(DiagnosticSeverity::WARNING) => (
                    "Warning",
                    "⚠",
                    self.theme.read().unwrap().diagnostic_warning_fg,
                ),
                Some(DiagnosticSeverity::INFORMATION) => {
                    ("Info", "ℹ", self.theme.read().unwrap().diagnostic_info_fg)
                }
                Some(DiagnosticSeverity::HINT) => {
                    ("Hint", "ℹ", self.theme.read().unwrap().diagnostic_hint_fg)
                }
                _ => ("Diagnostic", "•", self.theme.read().unwrap().popup_text_fg),
            };

            let header_style = Style::default()
                .fg(severity_color)
                .add_modifier(Modifier::BOLD);
            let mut header = StyledLine::new();
            header.push(format!("{} {}", marker, label), header_style);
            if let Some(source) = diag.source.as_deref().filter(|s| !s.is_empty()) {
                // Dim italic source tag — reads as metadata, not as part
                // of the diagnostic text.
                header.push(
                    format!("  ({})", source),
                    Style::default()
                        .theme_fg(&self.theme.read().unwrap(), "ui.tab_inactive_fg")
                        .add_modifier(Modifier::ITALIC),
                );
            }
            out.push(header);

            // Message verbatim: one styled line per message line. Using
            // `popup_text_fg` lets themes override the body color; the
            // severity information is already conveyed by the header.
            for message_line in diag.message.lines() {
                let mut line = StyledLine::new();
                line.push(
                    message_line.to_string(),
                    Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_text_fg"),
                );
                out.push(line);
            }
        }
        out
    }

    /// Apply inlay hints to editor state as virtual text
    #[doc(hidden)]
    pub fn apply_inlay_hints_to_state(
        state: &mut crate::state::EditorState,
        hints: &[lsp_types::InlayHint],
    ) {
        use crate::view::virtual_text::VirtualTextPosition;
        use ratatui::style::{Color, Style};

        // Clear existing inlay hints, preserving unrelated virtual text such as ghost text.
        const INLAY_HINT_PREFIX: &str = "lsp-inlay:";
        state.virtual_texts.remove_by_prefix(INLAY_HINT_PREFIX);

        if hints.is_empty() {
            return;
        }

        // Fallback style for inlay hints - dimmed to not distract from actual
        // code. The actual on-screen color is resolved from the theme key
        // below (`editor.line_number_fg`) so the hints follow the active
        // theme. This fallback only applies when the theme doesn't define
        // the key.
        let hint_style = Style::default().fg(Color::Rgb(128, 128, 128));
        let hint_fg_theme_key = Some("editor.line_number_fg".to_string());

        for (idx, hint) in hints.iter().enumerate() {
            // Convert LSP position to byte offset
            let byte_offset = state.buffer.lsp_position_to_byte(
                hint.position.line as usize,
                hint.position.character as usize,
            );

            // Extract text from hint label
            let text = match &hint.label {
                lsp_types::InlayHintLabel::String(s) => s.clone(),
                lsp_types::InlayHintLabel::LabelParts(parts) => {
                    parts.iter().map(|p| p.value.as_str()).collect::<String>()
                }
            };

            // LSP inlay hint positions are insertion points between characters.
            // For positions within the buffer, render hints before the character at the
            // byte offset so they appear at the correct location (e.g., before punctuation
            // or newline). Hints at or beyond EOF are anchored to the last character and
            // rendered after it.
            if state.buffer.is_empty() {
                continue;
            }

            // Pick the anchor character for this hint. If the LSP-computed
            // byte lies on a line terminator (\n or the \r of a CRLF), the
            // "following character" is the first byte of the next line.
            // Anchoring to it would make the hint drift one line down on
            // any whitespace edit adjacent to the brace (issue #1572), so
            // instead anchor to the *preceding* non-newline character with
            // `AfterChar`. That keeps the hint stuck to the glyph the LSP
            // intended to annotate even as edits shift bytes around it.
            let buf_len = state.buffer.len();
            let byte_here = if byte_offset < buf_len {
                state
                    .buffer
                    .slice_bytes(byte_offset..byte_offset + 1)
                    .first()
                    .copied()
            } else {
                None
            };
            let at_line_break = matches!(byte_here, Some(b'\n' | b'\r'));

            let (byte_offset, position) = if byte_offset >= buf_len {
                // Hint is at EOF: anchor to last character and render
                // after it.
                (buf_len.saturating_sub(1), VirtualTextPosition::AfterChar)
            } else if at_line_break && byte_offset > 0 {
                // Hint points past the last glyph on a line: anchor to
                // that glyph with AfterChar so the marker cannot drift
                // onto a subsequent line when whitespace is edited.
                (byte_offset - 1, VirtualTextPosition::AfterChar)
            } else {
                (byte_offset, VirtualTextPosition::BeforeChar)
            };

            // Use the hint text as-is - spacing is handled during rendering
            let display_text = text;

            // Left gravity: a hint rendered *before* its anchor belongs in
            // front of anything typed at that anchor. Without it, pressing
            // Enter with the cursor on a hint's anchor dragged the hint onto
            // the next line until the debounced refresh arrived (#722).
            // `AfterChar` hints — the end-of-line anchoring from #1572 —
            // keep the default right gravity so they travel with their glyph.
            let gravity = match position {
                VirtualTextPosition::BeforeChar => crate::view::virtual_text::MarkerGravity::Left,
                _ => crate::view::virtual_text::MarkerGravity::Right,
            };
            let string_id = format!(
                "{}{}:{}:{}",
                INLAY_HINT_PREFIX, hint.position.line, hint.position.character, idx
            );

            state.virtual_texts.add_with_id_and_theme_keys(
                byte_offset,
                display_text,
                hint_style,
                hint_fg_theme_key.clone(),
                None,
                position,
                0, // Default priority
                string_id,
                None,
                false,
                gravity,
            );
        }

        tracing::debug!("Applied {} inlay hints as virtual text", hints.len());
    }

    /// Why a just-completed LSP request came back empty, when the reason
    /// is that it never got an answer.
    ///
    /// A request that expires after its timeout reaches the feature as
    /// "no result", so "No definition found" and "No hover information
    /// available" were reported for a server that simply never replied
    /// (issue #2197). When *this* request's method expired for this
    /// buffer's language a moment ago, say that instead.
    ///
    /// Deliberately narrow: it matches on the method the feature actually
    /// asked for, and consumes the record, so one expiry explains one empty
    /// result and never a later, genuinely empty answer.
    fn expired_request_message(&mut self, method: &str) -> Option<String> {
        let language = self
            .buffers()
            .get(&self.active_buffer())
            .map(|state| state.language.clone())?;

        // Records are keyed by the label the server registered under, which
        // for a universal server is `"universal"`, not the buffer's language.
        // Accept either, the same way `is_lsp_server_ready` does.
        let window = self.active_window();
        let key = window
            .lsp_request_timeouts
            .iter()
            .find(|((lang, recorded_method), record)| {
                recorded_method == method
                    && (lang == &language
                        || window
                            .lsp
                            .server_scope(lang, &record.server_name)
                            .map(|scope| scope.accepts(&language))
                            .unwrap_or(false))
            })
            .map(|(key, _)| key.clone())?;

        let record = self.active_window().lsp_request_timeouts.get(&key)?;
        let explains = record.explains_empty_result();
        let timeout_secs = record.timeout.as_secs();
        self.active_window_mut().lsp_request_timeouts.remove(&key);
        if !explains {
            return None;
        }
        Some(format!(
            "LSP ({}): no answer — '{}' timed out after {}s",
            language, method, timeout_secs,
        ))
    }

    /// Request LSP find references at current cursor position
    pub(crate) fn request_references(&mut self) -> AnyhowResult<()> {
        use crate::primitives::word_navigation::{find_word_end, find_word_start};

        let cursor_pos = self.active_cursors().primary().position;
        let (line, character, symbol) = {
            let state = self.active_state();
            let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
            let word_start = find_word_start(&state.buffer, cursor_pos);
            let word_end = find_word_end(&state.buffer, cursor_pos);
            let symbol = String::from_utf8_lossy(&state.buffer.slice_bytes(word_start..word_end))
                .into_owned();
            (line, character, symbol)
        };

        let buffer_id = self.active_buffer();
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(
                buffer_id,
                LspFeature::References,
                |handle, uri, _language| {
                    let result = handle.references(
                        request_id,
                        uri.as_uri().clone(),
                        line as u32,
                        character as u32,
                    );
                    if result.is_ok() {
                        tracing::info!(
                            "Requested find references at {}:{}:{} (byte_pos={})",
                            uri.as_str(),
                            line,
                            character,
                            cursor_pos
                        );
                    }
                    result.is_ok()
                },
            )
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut().pending_references_request = Some(request_id);
            self.active_window_mut().pending_references_symbol = symbol;
        }

        Ok(())
    }

    /// Whether `buffer_id`'s language has a server running and initialized,
    /// yet none that offers `feature` — the request found no server because
    /// the servers don't support it, not because none is up yet.
    fn lsp_server_lacks_feature(&self, buffer_id: BufferId, feature: LspFeature) -> bool {
        let Some(language) = self.buffers().get(&buffer_id).map(|s| s.language.clone()) else {
            return false;
        };
        let Some(lsp) = self.lsp() else {
            return false;
        };
        lsp.has_handles(&language)
            && !lsp.has_initializing_handle(&language, feature)
            && lsp.handles_for_feature(&language, feature).is_empty()
    }

    /// Request LSP go-to-implementation at current cursor position
    pub(crate) fn request_implementation(&mut self) -> AnyhowResult<()> {
        use crate::primitives::word_navigation::{find_word_end, find_word_start};

        let cursor_pos = self.active_cursors().primary().position;
        let (line, character, symbol) = {
            let state = self.active_state();
            let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
            let word_start = find_word_start(&state.buffer, cursor_pos);
            let word_end = find_word_end(&state.buffer, cursor_pos);
            let symbol = String::from_utf8_lossy(&state.buffer.slice_bytes(word_start..word_end))
                .into_owned();
            (line, character, symbol)
        };

        let buffer_id = self.active_buffer();
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(
                buffer_id,
                LspFeature::Implementation,
                |handle, uri, _language| {
                    let result = handle.implementation(
                        request_id,
                        uri.as_uri().clone(),
                        line as u32,
                        character as u32,
                    );
                    if result.is_ok() {
                        tracing::info!(
                            "Requested go-to-implementation at {}:{}:{} (byte_pos={})",
                            uri.as_str(),
                            line,
                            character,
                            cursor_pos
                        );
                    }
                    result.is_ok()
                },
            )
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut().pending_implementation_request = Some(request_id);
            self.active_window_mut().pending_implementation_symbol = symbol;
        } else if self.lsp_server_lacks_feature(buffer_id, LspFeature::Implementation) {
            // A ready server that doesn't do implementations (e.g. pyright):
            // say so rather than doing nothing.
            self.set_status_message(t!("lsp.implementation_not_supported").to_string());
        }

        Ok(())
    }

    /// Request LSP signature help at current cursor position
    pub(crate) fn request_signature_help(&mut self) {
        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let state = self.active_state();

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);
        let buffer_id = self.active_buffer();
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(
                buffer_id,
                LspFeature::SignatureHelp,
                |handle, uri, _language| {
                    let result = handle.signature_help(
                        request_id,
                        uri.as_uri().clone(),
                        line as u32,
                        character as u32,
                    );
                    if result.is_ok() {
                        tracing::info!(
                            "Requested signature help at {}:{}:{} (byte_pos={})",
                            uri.as_str(),
                            line,
                            character,
                            cursor_pos
                        );
                    }
                    result.is_ok()
                },
            )
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut().pending_signature_help_request = Some(request_id);
        }
    }

    /// Handle signature help response from LSP
    pub(crate) fn handle_signature_help_response(
        &mut self,
        request_id: u64,
        signature_help: Option<lsp_types::SignatureHelp>,
    ) {
        // Check if this response is for the current pending request
        if self.active_window_mut().pending_signature_help_request != Some(request_id) {
            tracing::debug!("Ignoring stale signature help response: {}", request_id);
            return;
        }

        self.active_window_mut().pending_signature_help_request = None;
        let signature_help = match signature_help {
            Some(help) if !help.signatures.is_empty() => help,
            _ => {
                tracing::debug!("No signature help available");
                return;
            }
        };

        // Get the active signature
        let active_signature_idx = signature_help.active_signature.unwrap_or(0) as usize;
        let signature = match signature_help.signatures.get(active_signature_idx) {
            Some(sig) => sig,
            None => return,
        };

        // Build the display content as markdown
        let mut content = String::new();

        // Add the signature label (function signature)
        content.push_str(&signature.label);
        content.push('\n');

        // Add parameter highlighting info
        let active_param = signature_help
            .active_parameter
            .or(signature.active_parameter)
            .unwrap_or(0) as usize;

        // If there are parameters, highlight the active one
        if let Some(params) = &signature.parameters {
            if let Some(param) = params.get(active_param) {
                // Get parameter label
                let param_label = match &param.label {
                    lsp_types::ParameterLabel::Simple(s) => s.clone(),
                    lsp_types::ParameterLabel::LabelOffsets(offsets) => {
                        // Extract substring from signature label
                        let start = offsets[0] as usize;
                        let end = offsets[1] as usize;
                        if end <= signature.label.len() {
                            signature.label[start..end].to_string()
                        } else {
                            String::new()
                        }
                    }
                };

                if !param_label.is_empty() {
                    content.push_str(&format!("\n> {}\n", param_label));
                }

                // Add parameter documentation if available
                if let Some(doc) = &param.documentation {
                    let doc_text = match doc {
                        lsp_types::Documentation::String(s) => s.clone(),
                        lsp_types::Documentation::MarkupContent(m) => m.value.clone(),
                    };
                    if !doc_text.is_empty() {
                        content.push('\n');
                        content.push_str(&doc_text);
                        content.push('\n');
                    }
                }
            }
        }

        // Add function documentation if available
        if let Some(doc) = &signature.documentation {
            let doc_text = match doc {
                lsp_types::Documentation::String(s) => s.clone(),
                lsp_types::Documentation::MarkupContent(m) => m.value.clone(),
            };
            if !doc_text.is_empty() {
                content.push_str("\n---\n\n");
                content.push_str(&space_doc_paragraphs(&doc_text));
            }
        }

        // Create a popup with markdown rendering (like hover popup)
        use crate::view::popup::{Popup, PopupPosition};
        use ratatui::style::Style;

        let mut popup = Popup::markdown(
            &content,
            &self.theme.read().unwrap(),
            Some(&self.grammar_registry),
        );
        popup.title = Some(t!("lsp.popup_signature").to_string());
        popup.transient = true;
        popup.position = PopupPosition::BelowCursor;
        popup.width = 60;
        popup.max_height = 20;
        popup.border_style =
            Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_border_fg");
        popup.background_style =
            Style::default().theme_bg(&self.theme.read().unwrap(), "ui.popup_bg");
        popup.focus_key_hint = self.popup_focus_key_hint();

        // Show the popup
        let __buffer_id = self.active_buffer();
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
        {
            state.popups.show(popup);
            tracing::info!(
                "Showing signature help popup for {} signatures",
                signature_help.signatures.len()
            );
        }
    }

    /// Whether a language server's finding covers the text at `byte` of
    /// `buffer_id`.
    pub(crate) fn lsp_diagnostic_covers(
        &self,
        buffer_id: crate::model::event::BufferId,
        byte: usize,
    ) -> bool {
        let window = self.active_window();
        let (Some(state), Some(diagnostics)) = (
            window.buffers.get(&buffer_id),
            window
                .buffer_metadata
                .get(&buffer_id)
                .and_then(|m| m.file_uri())
                .and_then(|uri| window.stored_diagnostics.get(uri.as_str())),
        ) else {
            return false;
        };
        let (line, character) = state.buffer.position_to_lsp_position(byte);
        diagnostics
            .iter()
            .any(|d| lsp_range_contains(&d.range, line as u32, character as u32))
    }

    /// Request LSP code actions at current cursor position.
    /// Sends code action requests to all eligible servers for merged results.
    pub(crate) fn request_code_actions(&mut self) -> AnyhowResult<()> {
        // A new invocation starts a fresh batch. Cancel any previous
        // in-flight code-action requests so their late responses are
        // ignored (handle_code_actions_response drops responses whose
        // request_id isn't in pending_code_actions_requests). Without
        // this, actions from a prior cursor position would be merged
        // into the new popup — same bug class we already avoid for
        // completion (sinelaw/fresh#1514) and inlay hints (multi-buffer
        // quiescent).
        if !self
            .active_window()
            .pending_code_actions_requests
            .is_empty()
        {
            let ids: Vec<u64> = self
                .active_window_mut()
                .pending_code_actions_requests
                .drain()
                .collect();
            for request_id in ids {
                tracing::debug!(
                    "Canceling previous pending LSP code actions request {}",
                    request_id
                );
                self.active_window_mut().send_lsp_cancel_request(request_id);
            }
        }
        self.active_window_mut()
            .pending_code_actions_server_names
            .clear();
        self.active_window_mut().pending_code_actions = None;

        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let selection_range = self.active_cursors().primary().selection_range();
        let state = self.active_state();

        // Convert byte position to LSP position (line, UTF-16 code units)
        let (line, character) = state.buffer.position_to_lsp_position(cursor_pos);

        // Get selection range (if any) or use cursor position
        let (start_line, start_char, end_line, end_char) = if let Some(range) = selection_range {
            let (s_line, s_char) = state.buffer.position_to_lsp_position(range.start);
            let (e_line, e_char) = state.buffer.position_to_lsp_position(range.end);
            (s_line as u32, s_char as u32, e_line as u32, e_char as u32)
        } else {
            (line as u32, character as u32, line as u32, character as u32)
        };

        let buffer_id = self.active_buffer();

        // Populate `context.diagnostics` with stored diagnostics whose ranges
        // overlap the code-action request range. Many servers (clangd,
        // eslint, ...) gate quickfix actions on this — without it, every
        // diagnostic-driven "fix available" produces zero actions
        // (sinelaw/fresh#2212).
        let diagnostics: Vec<lsp_types::Diagnostic> = {
            let window = self.active_window();
            window
                .buffer_metadata
                .get(&buffer_id)
                .and_then(|m| m.file_uri())
                .and_then(|uri| window.stored_diagnostics.get(uri.as_str()))
                .map(|diags| {
                    diags
                        .iter()
                        .filter(|d| {
                            lsp_range_overlaps(&d.range, start_line, start_char, end_line, end_char)
                        })
                        .cloned()
                        .collect()
                })
                .unwrap_or_default()
        };

        // Pre-allocate request IDs for all eligible servers
        let base_request_id = self.active_window_mut().next_lsp_request_id;
        let counter = std::sync::atomic::AtomicU64::new(0);

        let results = self.with_all_lsp_for_buffer_feature_named(
            buffer_id,
            LspFeature::CodeAction,
            |handle, uri, _language, server_name| {
                let idx = counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let request_id = base_request_id + idx;
                let result = handle.code_actions(
                    request_id,
                    uri.as_uri().clone(),
                    start_line,
                    start_char,
                    end_line,
                    end_char,
                    diagnostics.clone(),
                );
                if result.is_ok() {
                    tracing::info!(
                        "Requested code actions at {}:{}:{}-{}:{} (byte_pos={}, request_id={}, server={})",
                        uri.as_str(),
                        start_line,
                        start_char,
                        end_line,
                        end_char,
                        cursor_pos,
                        request_id,
                        server_name
                    );
                }
                (request_id, result.is_ok(), server_name.to_string())
            },
        );

        let mut sent_ids = Vec::new();
        for (request_id, ok, server_name) in &results {
            if *ok {
                sent_ids.push(*request_id);
                self.active_window_mut()
                    .pending_code_actions_server_names
                    .insert(*request_id, server_name.clone());
            }
        }
        // Advance the ID counter past all allocated IDs
        self.active_window_mut().next_lsp_request_id = base_request_id + results.len() as u64;

        if !sent_ids.is_empty() {
            // pending_code_actions was already cleared above alongside the
            // cancel-previous-requests logic.
            self.active_window_mut()
                .pending_code_actions_requests
                .extend(sent_ids);
        }

        Ok(())
    }

    /// Handle code actions response from LSP.
    /// Supports merging from multiple servers: each response extends the action
    /// list, and the popup is shown/updated with each arriving response.
    pub(crate) fn handle_code_actions_response(
        &mut self,
        request_id: u64,
        actions: Vec<lsp_types::CodeActionOrCommand>,
    ) {
        // Check if this response is for one of the pending requests
        if !self
            .active_window_mut()
            .pending_code_actions_requests
            .remove(&request_id)
        {
            tracing::debug!("Ignoring stale code actions response: {}", request_id);
            return;
        }

        // Look up the server name for this request
        let server_name = self
            .active_window_mut()
            .pending_code_actions_server_names
            .remove(&request_id)
            .unwrap_or_default();

        if actions.is_empty() {
            // Only show "no code actions" if all responses are in and we have nothing
            if self
                .active_window()
                .pending_code_actions_requests
                .is_empty()
                && self
                    .active_window_mut()
                    .pending_code_actions
                    .as_ref()
                    .is_none_or(|a| a.is_empty())
            {
                self.set_status_message(t!("lsp.no_code_actions").to_string());
            }
            return;
        }

        // Tag each action with its server name and store/extend for merging
        let tagged_actions: Vec<(String, lsp_types::CodeActionOrCommand)> = actions
            .into_iter()
            .map(|a| (server_name.clone(), a))
            .collect();

        match &mut self.active_window_mut().pending_code_actions {
            Some(existing) => {
                existing.extend(tagged_actions);
                tracing::debug!("Extended code actions, now {} total", existing.len());
            }
            None => {
                self.active_window_mut().pending_code_actions = Some(tagged_actions);
            }
        }

        // Build list items from all accumulated code actions
        use crate::view::popup::{Popup, PopupListItem, PopupPosition};
        use ratatui::style::Style;

        // How each server asks for its actions to be offered: a server with
        // an entry has its fixes shown as the text they put in and its
        // commands under the labels it gives, without the number and kind a
        // code action is otherwise listed with.
        let menus = self.config().code_action_menus.clone();
        // The text a fix offered as its replacement replaces: the menu's
        // title, so the misspelled word heads its corrections.
        let mut replaced: Option<lsp_types::Range> = None;
        let items: Vec<PopupListItem> = {
            let all_actions = self.active_window().pending_code_actions.as_ref().unwrap();
            let multiple_servers = {
                let mut names = std::collections::HashSet::new();
                for (name, _) in all_actions {
                    names.insert(name.as_str());
                }
                names.len() > 1
            };
            all_actions
                .iter()
                .enumerate()
                .filter_map(|(i, (srv_name, action))| {
                    let row = |text: String, detail: Option<String>| PopupListItem {
                        // The action's place in what the servers answered:
                        // the list is built once from that answer and never
                        // re-ranked, and `data` indexes it the same way.
                        id: format!("action:{i}"),
                        text,
                        detail,
                        icon: None,
                        data: Some(i.to_string()),
                        disabled: false,
                    };
                    if let Some(menu) = menus.get(srv_name) {
                        let command = match action {
                            lsp_types::CodeActionOrCommand::Command(cmd) => Some(cmd),
                            lsp_types::CodeActionOrCommand::CodeAction(ca) if ca.edit.is_none() => {
                                ca.command.as_ref()
                            }
                            lsp_types::CodeActionOrCommand::CodeAction(_) => None,
                        };
                        if let Some(cmd) = command {
                            if menu.commands.is_empty() {
                                return Some(row(cmd.title.clone(), None));
                            }
                            return menu
                                .commands
                                .get(&cmd.command)
                                .map(|label| row(label.clone(), None));
                        }
                        if let lsp_types::CodeActionOrCommand::CodeAction(ca) = action {
                            if menu.replacements_as_text {
                                if let Some((range, text)) = single_line_replacement(ca) {
                                    replaced.get_or_insert(range);
                                    return Some(row(text, None));
                                }
                            }
                            return Some(row(ca.title.clone(), None));
                        }
                    }
                    let title = match action {
                        lsp_types::CodeActionOrCommand::Command(cmd) => &cmd.title,
                        lsp_types::CodeActionOrCommand::CodeAction(ca) => &ca.title,
                    };
                    let kind = match action {
                        lsp_types::CodeActionOrCommand::CodeAction(ca) => {
                            ca.kind.as_ref().map(|k| k.as_str().to_string())
                        }
                        _ => None,
                    };
                    let detail = if multiple_servers && !srv_name.is_empty() {
                        match kind {
                            Some(k) => Some(format!("[{}] {}", srv_name, k)),
                            None => Some(format!("[{}]", srv_name)),
                        }
                    } else {
                        kind
                    };
                    Some(row(format!("{}. {}", i + 1, title), detail))
                })
                .collect()
        };
        if items.is_empty() {
            return;
        }
        // A menu of words and short labels is as wide as they are, not as
        // wide as a sentence-titled action would need.
        let all_short = self
            .active_window()
            .pending_code_actions
            .as_ref()
            .is_some_and(|all| all.iter().all(|(srv, _)| menus.contains_key(srv)));
        let replaced_text = replaced.and_then(|r| {
            let state = self.active_state();
            let start = state
                .buffer
                .lsp_position_to_byte(r.start.line as usize, r.start.character as usize);
            let end = state
                .buffer
                .lsp_position_to_byte(r.end.line as usize, r.end.character as usize);
            (start < end).then(|| {
                String::from_utf8_lossy(&state.buffer.slice_bytes(start..end)).into_owned()
            })
        });
        let widest = items
            .iter()
            .map(|it| it.text.chars().count())
            .chain(replaced_text.as_ref().map(|t| t.chars().count() + 2))
            .max()
            .unwrap_or(0);

        let mut popup = Popup::list(items, &self.theme.read().unwrap());
        popup.kind = crate::view::popup::PopupKind::Action;
        popup.title = Some(match (&replaced_text, all_short) {
            (Some(word), true) => word.clone(),
            _ => t!("lsp.popup_code_actions").to_string(),
        });
        popup.position = PopupPosition::BelowCursor;
        // The border and a cell of room each side.
        popup.width = if all_short {
            (widest as u16 + 4).clamp(16, 60)
        } else {
            60
        };
        popup.max_height = 15;
        popup.border_style =
            Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_border_fg");
        popup.background_style =
            Style::default().theme_bg(&self.theme.read().unwrap(), "ui.popup_bg");
        // Confirm reads the selected row's `data` as an index into
        // `self.active_window_mut().pending_code_actions` — the heavy lsp_types payload
        // stays on the Editor to keep the view crate LSP-free.
        popup.resolver = crate::view::popup::PopupResolver::CodeAction;
        // Code actions are an explicit user invocation (`lsp_code_actions`
        // command); the user expects to choose immediately, so the popup
        // grabs focus on creation. Unfocused-by-default behavior applies
        // only to popups that *appear under the cursor* (completion,
        // hover, signature help, the LSP-server auto-prompt).
        popup.focused = true;

        // Show the popup, replacing any existing action popup to avoid stacking
        let __buffer_id = self.active_buffer();
        let action_count = self
            .active_window()
            .pending_code_actions
            .as_ref()
            .map_or(0, |v| v.len());
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
        {
            state.popups.show_or_replace(popup);
            tracing::info!("Showing code actions popup with {} actions", action_count);
        }
    }

    /// Execute a code action by index from the stored pending_code_actions.
    pub(crate) fn execute_code_action(&mut self, index: usize) {
        let action = match &self.active_window_mut().pending_code_actions {
            Some(actions) => actions.get(index).map(|(_, a)| a.clone()),
            None => None,
        };

        let Some(action) = action else {
            tracing::warn!("Code action index {} out of range", index);
            return;
        };

        match action {
            lsp_types::CodeActionOrCommand::CodeAction(ca) => {
                // If the action has no edit and no command, it may need resolve first.
                // Only resolve if the action has `data` and the server supports resolveProvider.
                if ca.edit.is_none()
                    && ca.command.is_none()
                    && ca.data.is_some()
                    && self.active_window().server_supports_code_action_resolve()
                {
                    tracing::info!(
                        "Code action '{}' needs resolve, sending codeAction/resolve",
                        ca.title
                    );
                    self.send_code_action_resolve(ca);
                    return;
                }
                self.execute_resolved_code_action(ca);
            }
            lsp_types::CodeActionOrCommand::Command(cmd) => {
                self.send_execute_command(cmd);
            }
        }
    }

    /// Execute a code action that has been fully resolved (has edit and/or command).
    pub(crate) fn execute_resolved_code_action(&mut self, ca: lsp_types::CodeAction) {
        let title = ca.title.clone();

        // Apply workspace edit if present
        if let Some(edit) = ca.edit {
            match self.apply_workspace_edit(edit) {
                // A refused operation has already named the file it was
                // about; leave that message in place rather than reporting
                // the action as applied.
                Ok(applied) if applied.refused > 0 => {}
                Ok(applied) => {
                    self.set_status_message(
                        t!(
                            "lsp.code_action_applied",
                            title = &title,
                            count = applied.changes
                        )
                        .to_string(),
                    );
                }
                Err(e) => {
                    self.set_status_message(format!("Code action failed: {e}"));
                    return;
                }
            }
        }

        // Execute command if present (may trigger workspace/applyEdit from server)
        if let Some(cmd) = ca.command {
            self.send_execute_command(cmd);
        }
    }

    /// Send workspace/executeCommand to the LSP server
    fn send_execute_command(&mut self, cmd: lsp_types::Command) {
        tracing::info!("Executing LSP command: {} ({})", cmd.title, cmd.command);
        self.set_status_message(
            t!(
                "lsp.code_action_applied",
                title = &cmd.title,
                count = 0_usize
            )
            .to_string(),
        );

        // Get the language for this buffer to find the right LSP handle
        let language = match self
            .buffers()
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
        {
            Some(l) => l,
            None => return,
        };

        let __active_id = self.active_window.clone();

        if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
            for sh in lsp.get_handles_mut(&language) {
                if let Err(e) = sh
                    .handle
                    .execute_command(cmd.command.clone(), cmd.arguments.clone())
                {
                    tracing::warn!("Failed to send executeCommand to '{}': {}", sh.name, e);
                }
            }
        }
    }

    /// Send codeAction/resolve to the LSP server
    fn send_code_action_resolve(&mut self, action: lsp_types::CodeAction) {
        let language = match self
            .buffers()
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
        {
            Some(l) => l,
            None => return,
        };

        self.active_window_mut().next_lsp_request_id += 1;
        let request_id = self.active_window_mut().next_lsp_request_id;

        let __active_id = self.active_window.clone();

        if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
            for sh in lsp.get_handles_mut(&language) {
                if let Err(e) = sh.handle.code_action_resolve(request_id, action.clone()) {
                    tracing::warn!("Failed to send codeAction/resolve to '{}': {}", sh.name, e);
                }
            }
        }
    }

    /// Handle a resolved completion item — apply additional_text_edits (e.g. auto-imports).
    ///
    /// Only the answer to the resolve request that is still outstanding may
    /// edit the buffer. Responses are applied as the server returned them
    /// (no lookup by label), so accepting the *reply* of a request the user
    /// has moved past would insert an import for a candidate that is no
    /// longer the accepted one.
    pub(crate) fn handle_completion_resolved(
        &mut self,
        request_id: u64,
        item: lsp_types::CompletionItem,
    ) {
        if self.active_window().pending_completion_resolve_request != Some(request_id) {
            tracing::debug!(
                "Ignoring completionItem/resolve response for outdated request {}",
                request_id
            );
            return;
        }
        self.active_window_mut().pending_completion_resolve_request = None;

        if let Some(additional_edits) = item.additional_text_edits {
            if !additional_edits.is_empty() {
                tracing::info!(
                    "Applying {} additional text edits from completion resolve",
                    additional_edits.len()
                );
                let buffer_id = self.active_buffer();
                if let Err(e) = self.apply_lsp_text_edits(buffer_id, additional_edits) {
                    tracing::error!("Failed to apply completion additional_text_edits: {}", e);
                }
            }
        }
    }

    /// Apply formatting edits from textDocument/formatting response.
    pub(crate) fn apply_formatting_edits(
        &mut self,
        uri: &str,
        edits: Vec<lsp_types::TextEdit>,
    ) -> AnyhowResult<usize> {
        // Find the buffer for this URI
        let buffer_id = self
            .active_window()
            .buffer_metadata
            .iter()
            .find(|(_, meta)| meta.file_uri().map(|u| u.as_str() == uri).unwrap_or(false))
            .map(|(id, _)| *id);

        if let Some(buffer_id) = buffer_id {
            let count = self.apply_lsp_text_edits(buffer_id, edits)?;
            self.set_status_message(format!("Formatted ({} edits)", count));
            Ok(count)
        } else {
            tracing::warn!("Cannot apply formatting: no buffer for URI {}", uri);
            Ok(0)
        }
    }

    /// Request document formatting from LSP.
    ///
    /// When the primary cursor has an active selection and the server
    /// advertises range formatting, only the selected range is formatted
    /// (`textDocument/rangeFormatting`) — mirroring VS Code's "Format
    /// Selection". Otherwise the whole document is formatted
    /// (`textDocument/formatting`).
    pub(crate) fn request_formatting(&mut self) {
        let buffer_id = self.active_buffer();
        let metadata = match self.active_window().buffer_metadata.get(&buffer_id) {
            Some(m) if m.lsp_enabled => m,
            _ => {
                self.set_status_message("LSP not available for this buffer".to_string());
                return;
            }
        };

        let uri = match metadata.file_uri() {
            Some(u) => u.clone(),
            None => return,
        };

        let language = match self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
            .map(|s| s.language.clone())
        {
            Some(l) => l,
            None => return,
        };

        let tab_size = self.config.editor.tab_size as u32;
        let insert_spaces = !self.config.editor.use_tabs;

        // Convert the active selection (if any) to LSP positions so we can
        // ask the server to format just that range.
        let selection_range = self.active_cursors().primary().selection_range();
        let selection_lsp = selection_range.map(|range| {
            let buffer = &self.active_state().buffer;
            let (s_line, s_char) = buffer.position_to_lsp_position(range.start);
            let (e_line, e_char) = buffer.position_to_lsp_position(range.end);
            (s_line as u32, s_char as u32, e_line as u32, e_char as u32)
        });

        self.active_window_mut().next_lsp_request_id += 1;
        let request_id = self.active_window_mut().next_lsp_request_id;

        let __active_id = self.active_window.clone();

        if let Some(lsp) = self.windows.get_mut(&__active_id).map(|w| &mut w.lsp) {
            if let Some(sh) = lsp.handle_for_feature_mut(&language, LspFeature::Format) {
                // Prefer range formatting when a selection is active and the
                // server supports it; otherwise format the whole document.
                let result = match selection_lsp {
                    Some((sl, sc, el, ec)) if sh.capabilities.document_range_formatting => {
                        sh.handle.document_range_formatting(
                            request_id,
                            uri.as_uri().clone(),
                            sl,
                            sc,
                            el,
                            ec,
                            tab_size,
                            insert_spaces,
                        )
                    }
                    _ => sh.handle.document_formatting(
                        request_id,
                        uri.as_uri().clone(),
                        tab_size,
                        insert_spaces,
                    ),
                };
                if let Err(e) = result {
                    tracing::warn!("Failed to request formatting: {}", e);
                }
            } else {
                self.set_status_message("Formatting not supported by LSP server".to_string());
            }
        }
    }

    /// Whether the active buffer's LSP server advertises range formatting
    /// (`textDocument/rangeFormatting`). Used to decide whether an active
    /// selection can be range-formatted instead of falling back to a
    /// whole-file external format.
    pub(crate) fn active_lsp_supports_range_formatting(&self) -> bool {
        let buffer_id = self.active_buffer();
        let lsp_enabled = self
            .active_window()
            .buffer_metadata
            .get(&buffer_id)
            .map(|m| m.lsp_enabled)
            .unwrap_or(false);
        if !lsp_enabled {
            return false;
        }
        let language = self.active_state().language.clone();
        self.active_window()
            .lsp
            .handle_for_feature(&language, LspFeature::Format)
            .map(|sh| sh.capabilities.document_range_formatting)
            .unwrap_or(false)
    }

    /// Handle find references response from LSP
    pub(crate) fn handle_references_response(
        &mut self,
        request_id: u64,
        locations: Vec<lsp_types::Location>,
    ) -> AnyhowResult<()> {
        tracing::info!(
            "handle_references_response: received {} locations for request_id={}",
            locations.len(),
            request_id
        );

        // Check if this response is for the current pending request
        if self.active_window_mut().pending_references_request != Some(request_id) {
            tracing::debug!("Ignoring stale references response: {}", request_id);
            return Ok(());
        }

        self.active_window_mut().pending_references_request = None;
        if locations.is_empty() {
            self.set_status_message(t!("lsp.no_references").to_string());
            return Ok(());
        }

        // Convert locations to hook args format. Each `loc.uri` is a
        // wire-side URI from the LSP, so wrap it in [`LspUri`] and run
        // it through the active authority's translation before
        // handing a host-path string to the references hook —
        // otherwise plugins (notably `find_references`) try to open
        // an in-container path on the host and fail.
        let translation = self.authority().programs().path_translation.clone();
        let lsp_locations: Vec<crate::services::plugins::hooks::LspLocation> = locations
            .iter()
            .map(|loc| {
                let wire = crate::app::types::LspUri::from_wire(loc.uri.clone());
                // Prefer the host-side path (after translation) so
                // plugin-side file ops resolve. Fall back to the raw
                // string for non-`file://` URIs so callers can still
                // see *something*.
                let file = if uri_scheme(&loc.uri) == Some("file") {
                    wire.to_host_path(translation.as_ref())
                        .map(|p| p.to_string_lossy().into_owned())
                        .unwrap_or_else(|| loc.uri.path().as_str().to_string())
                } else {
                    loc.uri.as_str().to_string()
                };

                crate::services::plugins::hooks::LspLocation {
                    file,
                    line: loc.range.start.line + 1, // LSP is 0-based, convert to 1-based
                    column: loc.range.start.character + 1, // LSP is 0-based
                }
            })
            .collect();

        let count = lsp_locations.len();
        let symbol = std::mem::take(&mut self.active_window_mut().pending_references_symbol);
        self.set_status_message(
            t!("lsp.found_references", count = count, symbol = &symbol).to_string(),
        );

        // Fire the lsp_references hook so plugins can display the results
        self.plugin_manager.read().unwrap().run_hook(
            "lsp_references",
            crate::services::plugins::hooks::HookArgs::LspReferences {
                symbol: symbol.clone(),
                locations: lsp_locations,
            },
        );

        tracing::info!(
            "Fired lsp_references hook with {} locations for symbol '{}'",
            count,
            symbol
        );

        Ok(())
    }

    /// Handle go-to-implementation response from LSP
    pub(crate) fn handle_implementation_response(
        &mut self,
        request_id: u64,
        locations: Vec<lsp_types::Location>,
    ) -> AnyhowResult<()> {
        tracing::info!(
            "handle_implementation_response: received {} locations for request_id={}",
            locations.len(),
            request_id
        );

        // Check if this response is for the current pending request
        if self.active_window_mut().pending_implementation_request != Some(request_id) {
            tracing::debug!("Ignoring stale implementation response: {}", request_id);
            return Ok(());
        }

        self.active_window_mut().pending_implementation_request = None;
        if locations.is_empty() {
            self.set_status_message(t!("lsp.no_implementation").to_string());
            return Ok(());
        }

        // Convert locations to hook args format. Each `loc.uri` is a
        // wire-side URI from the LSP, so wrap it in [`LspUri`] and run
        // it through the active authority's translation before handing
        // a host-path string to the implementation hook — otherwise
        // plugins try to open an in-container path on the host and fail.
        let translation = self.authority().programs().path_translation.clone();
        let lsp_locations: Vec<crate::services::plugins::hooks::LspLocation> = locations
            .iter()
            .map(|loc| {
                let wire = crate::app::types::LspUri::from_wire(loc.uri.clone());
                let file = if uri_scheme(&loc.uri) == Some("file") {
                    wire.to_host_path(translation.as_ref())
                        .map(|p| p.to_string_lossy().into_owned())
                        .unwrap_or_else(|| loc.uri.path().as_str().to_string())
                } else {
                    loc.uri.as_str().to_string()
                };

                crate::services::plugins::hooks::LspLocation {
                    file,
                    line: loc.range.start.line + 1, // LSP is 0-based, convert to 1-based
                    column: loc.range.start.character + 1, // LSP is 0-based
                }
            })
            .collect();

        let count = lsp_locations.len();
        let symbol = std::mem::take(&mut self.active_window_mut().pending_implementation_symbol);
        self.set_status_message(
            t!("lsp.found_implementations", count = count, symbol = &symbol).to_string(),
        );

        // Fire the lsp_implementation hook so plugins can display the results
        self.plugin_manager.read().unwrap().run_hook(
            "lsp_implementation",
            crate::services::plugins::hooks::HookArgs::LspImplementation {
                symbol: symbol.clone(),
                locations: lsp_locations,
            },
        );

        tracing::info!(
            "Fired lsp_implementation hook with {} locations for symbol '{}'",
            count,
            symbol
        );

        Ok(())
    }

    /// Apply a language server's edits of one buffer (a formatting's, a
    /// completion's), ordered as every client orders them
    /// ([`lsp_edit::ordered`]: overlapping ones are refused), as one undo
    /// step; how many there were.
    pub(crate) fn apply_lsp_text_edits(
        &mut self,
        buffer_id: BufferId,
        edits: Vec<lsp_types::TextEdit>,
    ) -> AnyhowResult<usize> {
        let edits = edits
            .into_iter()
            .map(|e| lsp_edit::TextEdit {
                start: (
                    e.range.start.line as usize,
                    e.range.start.character as usize,
                ),
                end: (e.range.end.line as usize, e.range.end.character as usize),
                text: e.new_text,
            })
            .collect();
        let edits = lsp_edit::ordered(edits).map_err(|why| anyhow::anyhow!("{why}"))?;
        self.apply_ordered_lsp_edits(buffer_id, &edits)
    }

    /// Apply edits of one buffer in the order given ([`lsp_edit::ordered`]'s:
    /// each applies to the text the protocol's positions were taken in), as
    /// one undo step; how many there were.
    fn apply_ordered_lsp_edits(
        &mut self,
        buffer_id: BufferId,
        edits: &[lsp_edit::TextEdit],
    ) -> AnyhowResult<usize> {
        if edits.is_empty() {
            return Ok(0);
        }
        // The cursor of a split showing the buffer.
        let cursor_id = {
            let split_id = self
                .active_window_mut()
                .split_manager_mut()
                .splits_for_buffer(buffer_id)
                .into_iter()
                .next()
                .unwrap_or_else(|| self.active_window().split_manager().active_split());
            self.active_window()
                .split_view_states()
                .get(&split_id)
                .map(|vs| vs.buffer_tab_state().cursors.primary_id())
                .unwrap_or_else(|| self.active_cursors().primary_id())
        };
        let state = self
            .buffers_mut()
            .get_mut(&buffer_id)
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "Buffer not found"))?;
        let prims = lsp_edit::prims(edits, |(line, character)| {
            state.buffer.lsp_position_to_byte(line, character)
        });
        let events: Vec<Event> = prims
            .into_iter()
            .map(|p| match p {
                crate::model::ot::Prim::Del { pos, len } => Event::Delete {
                    range: pos..pos + len,
                    deleted_text: state.get_edit_text(pos, pos + len),
                    cursor_id,
                },
                crate::model::ot::Prim::Ins { pos, text } => Event::Insert {
                    position: pos,
                    text: text.to_str_lossy().as_ref().into(),
                    cursor_id,
                },
            })
            .collect();
        if !events.is_empty() {
            self.apply_events_to_buffer_as_bulk_edit(buffer_id, events, "LSP Rename".to_string())?;
        }
        Ok(edits.len())
    }

    /// Whether a language server of the active buffer's language holds
    /// `path` at another version than `version`.
    fn lsp_holds_another_version(&self, path: &std::path::Path, version: u64) -> bool {
        let Some(lsp) = self.lsp() else {
            return false;
        };
        let language = self
            .buffers()
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
            .unwrap_or_default();
        lsp.get_handles(&language).iter().any(|sh| {
            sh.handle
                .document_version(path)
                .is_some_and(|current| current != version as i64)
        })
    }

    /// Refuse a language server's edit, saying why.
    fn refuse_workspace_edit(&mut self, why: String) -> AppliedEdit {
        tracing::warn!("Refused a language server's edit: {why}");
        self.set_status_message(why);
        AppliedEdit {
            changes: 0,
            refused: 1,
        }
    }

    /// Apply a language server's `WorkspaceEdit` (a rename's, a code
    /// action's, or one it asks for), read as every client reads one
    /// ([`lsp_edit::steps`]: a delete refuses it whole; a document's edits
    /// are ordered and may not overlap), step by step, as the browser and
    /// the workspace's own `workspace/applyEdit` make it. The files it
    /// creates and renames are the workspace server's file operations
    /// (`fs.create`, `fs.rename`: never over a file; `ignoreIfExists`
    /// skips them), and this window's buffers follow a rename. The edits of
    /// the documents between them are this editor's, each buffer's one undo
    /// step, made once every file of the run is open at the version the
    /// language server computed them against. A step that fails stops the
    /// edit there, saying why. An edit naming a file another workspace has
    /// open is refused whole: a file has one buffer, and it isn't this
    /// workspace's.
    ///
    /// Returns how many changes landed, and whether it was refused or
    /// stopped: a caller that reports success checks `refused` first, as
    /// the status line already says why.
    pub(crate) fn apply_workspace_edit(
        &mut self,
        workspace_edit: lsp_types::WorkspaceEdit,
    ) -> AnyhowResult<AppliedEdit> {
        use lsp_edit::{Refused, Step};
        let read = serde_json::to_value(&workspace_edit)
            .map_err(|e| Refused::Malformed(e.to_string()))
            .and_then(|e| lsp_edit::steps(&e));
        let steps = match read {
            Ok(steps) => steps,
            Err(Refused::Delete(uri)) => {
                let name = uri.rsplit('/').next().unwrap_or(&uri).to_string();
                let why = t!("lsp.delete_refused", name = &name).to_string();
                return Ok(self.refuse_workspace_edit(why));
            }
            Err(why) => return Ok(self.refuse_workspace_edit(format!("Not changed: {why}"))),
        };

        // Every file it names, as a path of this host, before anything is
        // made.
        let translation = self.authority().programs().path_translation.clone();
        let host = |uri: &str| {
            uri.parse::<lsp_types::Uri>()
                .ok()
                .and_then(|u| {
                    let uri = super::types::LspUri::from_wire(u);
                    super::lsp_uri_to_host_path(&uri, translation.as_ref()).ok()
                })
                .ok_or_else(|| format!("Not changed: {uri} is not a file"))
        };
        enum Planned {
            Edit(std::path::PathBuf, lsp_edit::FileEdit),
            Create(std::path::PathBuf, bool),
            Rename(std::path::PathBuf, std::path::PathBuf, bool),
        }
        let planned: Result<Vec<Planned>, String> = steps
            .into_iter()
            .map(|s| {
                Ok(match s {
                    Step::Edit(f) => Planned::Edit(host(&f.uri)?, f),
                    Step::Create {
                        uri,
                        ignore_if_exists,
                    } => Planned::Create(host(&uri)?, ignore_if_exists),
                    Step::Rename {
                        from,
                        to,
                        ignore_if_exists,
                    } => Planned::Rename(host(&from)?, host(&to)?, ignore_if_exists),
                })
            })
            .collect();
        let planned = match planned {
            Ok(planned) => planned,
            Err(why) => return Ok(self.refuse_workspace_edit(why)),
        };
        let elsewhere = planned
            .iter()
            .flat_map(|p| match p {
                Planned::Edit(path, _) | Planned::Create(path, _) => vec![path],
                Planned::Rename(from, to, _) => vec![from, to],
            })
            .find_map(|path| {
                let elsewhere = self.file_open_in_other_window(path)?;
                Some(format!(
                    "Not changed: {}: {elsewhere}; close it there first",
                    path.display()
                ))
            });
        if let Some(why) = elsewhere {
            return Ok(self.refuse_workspace_edit(why));
        }

        // Applying edits to a file opens it via `open_file`, which focuses
        // it in the active split. For a cross-file edit (e.g. a rename
        // invoked from a use site that also touches the definition's file)
        // that steals the active tab away from the buffer the user was
        // editing and drops them at the other buffer's stale cursor
        // position. Remember what was focused so we can restore it once all
        // edits are applied — a refactoring should never relocate the user
        // (matches VS Code / Sublime / IntelliJ). Issue #2599.
        let original_active = self.active_buffer();
        let docs = self.authority().shared_docs.clone();
        let files = |what: &str| {
            docs.clone()
                .ok_or_else(|| anyhow::anyhow!("{what}: the workspace is not connected"))
        };
        let mut changes = 0;
        let mut stopped = None;
        let mut i = 0;
        while i < planned.len() && stopped.is_none() {
            match &planned[i] {
                Planned::Create(path, ignore) => {
                    i += 1;
                    let made =
                        files("create a file").and_then(|docs| docs.create_for_edit(path, *ignore));
                    match made {
                        Ok(made) => changes += usize::from(made),
                        Err(e) => stopped = Some(Some(format!("{e:#}"))),
                    }
                }
                Planned::Rename(from, to, ignore) => {
                    i += 1;
                    let made = files("move a file")
                        .and_then(|docs| docs.rename_for_edit(from, to, *ignore));
                    match made {
                        Ok(true) => {
                            // The workspace's documents moved; this
                            // window's buffers of them follow.
                            self.relocate_buffers_for_rename(from, to);
                            changes += 1;
                        }
                        Ok(false) => {}
                        Err(e) => stopped = Some(Some(format!("{e:#}"))),
                    }
                }
                Planned::Edit(..) => {
                    let run: Vec<(&std::path::PathBuf, &lsp_edit::FileEdit)> = planned[i..]
                        .iter()
                        .map_while(|p| match p {
                            Planned::Edit(path, f) => Some((path, f)),
                            _ => None,
                        })
                        .collect();
                    i += run.len();
                    match self.apply_edit_run(&run) {
                        Ok(n) => changes += n,
                        Err(why) => stopped = Some(why),
                    }
                }
            }
        }

        // Restore focus to the buffer the user was editing when the edit
        // was invoked. Only if it still exists and focus actually moved
        // (single-file edits leave it untouched, so this is a no-op there).
        // `set_active_buffer` short-circuits when the buffer is already
        // active.
        if original_active != self.active_buffer() && self.buffers().get(&original_active).is_some()
        {
            self.set_active_buffer(original_active);
        }

        let refused = match stopped {
            None => 0,
            Some(why) => {
                if let Some(why) = why {
                    let why = format!("The language server's edit stopped: {why}");
                    tracing::warn!("{why}");
                    self.set_status_message(why);
                }
                1
            }
        };
        Ok(AppliedEdit { changes, refused })
    }

    /// Make the edits of a run of documents (see
    /// [`Self::apply_workspace_edit`]): every file is opened, and checked to
    /// be at the version its edits were computed against, before any is
    /// made; how many were. Why not, if not (none: it already said, or
    /// asked).
    fn apply_edit_run(
        &mut self,
        run: &[(&std::path::PathBuf, &lsp_edit::FileEdit)],
    ) -> Result<usize, Option<String>> {
        let mut buffers = Vec::with_capacity(run.len());
        for (path, f) in run {
            if f.version
                .is_some_and(|v| self.lsp_holds_another_version(path, v))
            {
                return Err(Some(format!(
                    "{} changed since the language server computed its edit",
                    path.display()
                )));
            }
            match self.open_file(path) {
                Ok(id) => buffers.push(id),
                Err(e) => {
                    if let Some(confirmation) =
                        e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                    {
                        self.start_large_file_encoding_confirmation(confirmation);
                        return Err(None);
                    }
                    return Err(Some(
                        t!("file.error_opening", error = e.to_string()).to_string(),
                    ));
                }
            }
        }
        let mut changes = 0;
        for ((_, f), id) in run.iter().zip(buffers) {
            changes += self
                .apply_ordered_lsp_edits(id, &f.edits)
                .map_err(|e| Some(format!("{e:#}")))?;
        }
        Ok(changes)
    }

    /// Handle rename response from LSP
    pub fn handle_rename_response(
        &mut self,
        _request_id: u64,
        result: Result<lsp_types::WorkspaceEdit, String>,
    ) -> AnyhowResult<()> {
        match result {
            Ok(workspace_edit) => {
                let applied = self.apply_workspace_edit(workspace_edit)?;
                // A refusal has already said which file it was about; saying
                // "renamed N occurrences" over the top of it would bury the
                // one thing the user needs to know.
                if applied.refused == 0 {
                    self.active_window_mut().status_message =
                        Some(t!("lsp.renamed", count = applied.changes).to_string());
                }
            }
            Err(error) => {
                // Per LSP spec: ContentModified errors (-32801) should NOT be shown to user
                if error.contains("content modified") || error.contains("-32801") {
                    tracing::debug!(
                        "LSP rename: ContentModified error (expected, ignoring): {}",
                        error
                    );
                    self.active_window_mut().status_message =
                        Some(t!("lsp.rename_cancelled").to_string());
                } else {
                    self.active_window_mut().status_message =
                        Some(t!("lsp.rename_failed", error = &error).to_string());
                }
            }
        }

        Ok(())
    }

    /// Apply events to a specific buffer using bulk edit optimization (O(n) vs O(n²))
    ///
    /// This is similar to `apply_events_as_bulk_edit` but works on a specific buffer
    /// (which may not be the active buffer) and handles LSP notifications correctly.
    pub(crate) fn apply_events_to_buffer_as_bulk_edit(
        &mut self,
        buffer_id: BufferId,
        events: Vec<Event>,
        description: String,
    ) -> AnyhowResult<()> {
        use crate::model::event::CursorId;

        if events.is_empty() {
            return Ok(());
        }

        // Create a temporary batch for collecting LSP changes (before applying)
        let batch_for_lsp = Event::Batch {
            events: events.clone(),
            description: description.clone(),
        };

        // IMPORTANT: Calculate LSP changes BEFORE applying to buffer!
        // The byte positions in the events are relative to the ORIGINAL buffer.
        let lsp_changes = self
            .active_window()
            .collect_lsp_changes_for_buffer(buffer_id, &batch_for_lsp);

        // Capture old cursor states from split view state
        // Find a split that has this buffer in its keyed_states
        let split_id_for_cursors = self
            .active_window_mut()
            .split_manager_mut()
            .splits_for_buffer(buffer_id)
            .into_iter()
            .next()
            .unwrap_or_else(|| self.active_window().split_manager().active_split());
        let old_cursors: Vec<(CursorId, usize, Option<usize>)> = self
            .active_window()
            .split_view_states()
            .get(&split_id_for_cursors)
            .and_then(|vs| vs.buffer_state(buffer_id))
            .map(|bvs| {
                bvs.cursors
                    .iter()
                    .map(|(id, c)| (id, c.position, c.anchor))
                    .collect()
            })
            .unwrap_or_default();

        // TODO: move this whole bulk-edit method to impl Window — the
        // body is window-scoped except for `send_lsp_changes_for_buffer`
        // at the tail which is LSP coordination on Editor. The block
        // below uses a single-window split borrow because the bulk edit
        // needs `&mut state` (buffer) and `&mut __vs_map` (split view
        // states) live together for the cursor-positioning loop.
        let __win = self
            .windows
            .get_mut(&self.active_window)
            .expect("active window must exist");
        let bulk_edit = __win
            .buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| -> AnyhowResult<Event> {
                // Snapshot buffer state for undo (piece tree + buffers)
                let old_snapshot = state.buffer.snapshot_buffer_state();

                // Convert events to edit tuples: (position, delete_len, insert_text)
                let mut edits: Vec<(usize, usize, String)> = Vec::new();
                for event in &events {
                    match event {
                        Event::Insert { position, text, .. } => {
                            edits.push((*position, 0, text.to_string()));
                        }
                        Event::Delete { range, .. } => {
                            edits.push((range.start, range.len(), String::new()));
                        }
                        _ => {}
                    }
                }

                // Sort edits by position descending (required by apply_bulk_edits)
                edits.sort_by_key(|b| std::cmp::Reverse(b.0));

                // Convert to references for apply_bulk_edits
                let edit_refs: Vec<(usize, usize, &str)> = edits
                    .iter()
                    .map(|(pos, del, text)| (*pos, *del, text.as_str()))
                    .collect();

                // Snapshot displaced markers before edits so undo can restore them exactly.
                let displaced_markers = state.capture_displaced_markers_bulk(&edits);

                // Apply bulk edits - O(n) instead of O(n²)
                let _delta = state.buffer.apply_bulk_edits(&edit_refs);

                // Calculate new cursor positions based on edits
                let mut position_deltas: Vec<(usize, isize)> = Vec::new();
                for (pos, del_len, text) in &edits {
                    let delta = text.len() as isize - *del_len as isize;
                    position_deltas.push((*pos, delta));
                }
                position_deltas.sort_by_key(|(pos, _)| *pos);

                let calc_shift = |original_pos: usize| -> isize {
                    let mut shift: isize = 0;
                    for (edit_pos, delta) in &position_deltas {
                        if *edit_pos < original_pos {
                            shift += delta;
                        }
                    }
                    shift
                };

                // Calculate new cursor positions
                let buffer_len = state.buffer.len();
                let new_cursors: Vec<(CursorId, usize, Option<usize>)> = old_cursors
                    .iter()
                    .map(|(id, pos, anchor)| {
                        let shift = calc_shift(*pos);
                        let new_pos = ((*pos as isize + shift).max(0) as usize).min(buffer_len);
                        let new_anchor = anchor.map(|a| {
                            let anchor_shift = calc_shift(a);
                            ((a as isize + anchor_shift).max(0) as usize).min(buffer_len)
                        });
                        (*id, new_pos, new_anchor)
                    })
                    .collect();

                // Snapshot buffer state after edits (for redo)
                let new_snapshot = state.buffer.snapshot_buffer_state();

                // Invalidate syntax highlighting
                state.highlighter.invalidate_all();

                // Apply new cursor positions to split view state
                if let Some(vs) = vs_map.get_mut(&split_id_for_cursors) {
                    if let Some(bvs) = vs.buffer_state_mut(buffer_id) {
                        for (cursor_id, new_pos, new_anchor) in &new_cursors {
                            if let Some(cursor) = bvs.cursors.get_mut(*cursor_id) {
                                cursor.position = *new_pos;
                                cursor.anchor = *new_anchor;
                            }
                        }
                    }
                }

                // Convert edit list to lengths-only for undo/redo marker replay.
                // Merge edits at the same position into a single replacement.
                let edit_lengths: Vec<(usize, usize, usize)> = {
                    let mut lengths: Vec<(usize, usize, usize)> = Vec::new();
                    for (pos, del_len, text) in &edits {
                        if let Some(last) = lengths.last_mut() {
                            if last.0 == *pos {
                                last.1 += del_len;
                                last.2 += text.len();
                                continue;
                            }
                        }
                        lengths.push((*pos, *del_len, text.len()));
                    }
                    lengths
                };

                // Adjust markers using merged net-delta
                for &(pos, del_len, ins_len) in &edit_lengths {
                    if del_len > 0 && ins_len > 0 {
                        if ins_len > del_len {
                            state.adjust_markers_for_insert(pos, ins_len - del_len);
                        } else if del_len > ins_len {
                            state.adjust_markers_for_delete(pos, del_len - ins_len);
                        }
                    } else if del_len > 0 {
                        state.adjust_markers_for_delete(pos, del_len);
                    } else if ins_len > 0 {
                        state.adjust_markers_for_insert(pos, ins_len);
                    }
                }

                Ok(Event::BulkEdit {
                    old_snapshot: Some(old_snapshot),
                    new_snapshot: Some(new_snapshot),
                    old_cursors,
                    new_cursors,
                    description,
                    edits: edit_lengths,
                    displaced_markers,
                })
            })
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "Buffer not found"))??;

        // Add to event log
        if let Some(event_log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
            event_log.append(bulk_edit);
        }

        // Notify LSP about the changes using pre-calculated positions
        self.active_window_mut()
            .send_lsp_changes_for_buffer(buffer_id, lsp_changes);

        Ok(())
    }

    /// Start rename mode - select the symbol at cursor and allow inline editing
    pub(crate) fn start_rename(&mut self) -> AnyhowResult<()> {
        // If server supports prepareRename, validate first
        if self.active_window().server_supports_prepare_rename() {
            self.active_window_mut().send_prepare_rename();
            return Ok(());
        }

        self.show_rename_prompt()
    }

    /// Handle prepareRename response — if valid, show rename prompt; if error, show message.
    pub(crate) fn handle_prepare_rename_response(
        &mut self,
        result: Result<serde_json::Value, String>,
    ) {
        match result {
            Ok(value) if !value.is_null() => {
                // prepareRename succeeded — show the rename prompt
                if let Err(e) = self.show_rename_prompt() {
                    self.set_status_message(format!("Rename failed: {e}"));
                }
            }
            Ok(_) => {
                self.set_status_message("Cannot rename at this position".to_string());
            }
            Err(e) => {
                self.set_status_message(format!("Cannot rename: {e}"));
            }
        }
    }

    /// Send textDocument/prepareRename to the LSP server
    /// Show the rename prompt (called directly or after prepareRename succeeds).
    fn show_rename_prompt(&mut self) -> AnyhowResult<()> {
        use crate::primitives::word_navigation::{find_word_end, find_word_start};

        // Get the current buffer and cursor position
        let cursor_pos = self.active_cursors().primary().position;
        let (word_start, word_end) = {
            let state = self.active_state();

            // Find the word boundaries
            let word_start = find_word_start(&state.buffer, cursor_pos);
            let word_end = find_word_end(&state.buffer, cursor_pos);

            // Check if we're on a word
            if word_start >= word_end {
                self.active_window_mut().status_message =
                    Some(t!("lsp.no_symbol_at_cursor").to_string());
                return Ok(());
            }

            (word_start, word_end)
        };

        // Get the word text
        let word_text = self.active_state_mut().get_text_range(word_start, word_end);

        // Create an overlay to highlight the symbol being renamed
        let overlay_handle = self.add_overlay(
            None,
            word_start..word_end,
            crate::model::event::OverlayFace::Background {
                color: (50, 100, 200), // Blue background for rename
            },
            100,
            Some(t!("lsp.popup_renaming").to_string()),
        );

        // Enter rename mode using the Prompt system
        // Store the rename metadata in the PromptType and pre-fill the input with the current name
        let mut prompt = Prompt::new(
            t!("prompt.label.rename_to").to_string(),
            PromptType::LspRename {
                original_text: word_text.clone(),
                start_pos: word_start,
                end_pos: word_end,
                overlay_handle,
            },
        );
        // Pre-fill the input with the current name and position cursor at the end
        prompt.set_input(word_text);

        self.set_prompt(prompt);
        Ok(())
    }

    /// Cancel rename mode - removes overlay if the prompt was for LSP rename
    pub(crate) fn cancel_rename_overlay(&mut self, handle: &crate::view::overlay::OverlayHandle) {
        self.remove_overlay(handle.clone());
    }

    /// Perform the actual LSP rename request
    pub(crate) fn perform_lsp_rename(
        &mut self,
        new_name: String,
        original_text: String,
        start_pos: usize,
        overlay_handle: crate::view::overlay::OverlayHandle,
    ) {
        // Remove the overlay first
        self.cancel_rename_overlay(&overlay_handle);

        // Check if the name actually changed
        if new_name == original_text {
            self.active_window_mut().status_message = Some(t!("lsp.name_unchanged").to_string());
            return;
        }

        // Use the position from when we entered rename mode, NOT the current cursor position
        // This ensures we send the rename request for the correct symbol even if cursor moved
        let rename_pos = start_pos;

        // Convert byte position to LSP position (line, UTF-16 code units)
        // LSP uses UTF-16 code units for character offsets, not byte offsets
        let state = self.active_state();
        let (line, character) = state.buffer.position_to_lsp_position(rename_pos);
        let buffer_id = self.active_buffer();
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(buffer_id, LspFeature::Rename, |handle, uri, _language| {
                let result = handle.rename(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                    new_name.clone(),
                );
                if result.is_ok() {
                    tracing::info!(
                        "Requested rename at {}:{}:{} to '{}'",
                        uri.as_str(),
                        line,
                        character,
                        new_name
                    );
                }
                result.is_ok()
            })
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
        } else if self
            .active_window()
            .buffer_metadata
            .get(&buffer_id)
            .and_then(|m| m.file_path())
            .is_none()
        {
            self.active_window_mut().status_message =
                Some(t!("lsp.cannot_rename_unsaved").to_string());
        }
    }

    /// Request inlay hints for the active buffer (if enabled and LSP available)
    pub(crate) fn request_inlay_hints_for_active_buffer(&mut self) {
        let buffer_id = self.active_buffer();
        self.request_inlay_hints_for_buffer(buffer_id);
    }

    /// Request inlay hints for a specific buffer (if enabled and LSP available)
    pub(crate) fn request_inlay_hints_for_buffer(&mut self, buffer_id: BufferId) {
        if !self.config.editor.enable_inlay_hints {
            return;
        }

        // Get line count and version from buffer state — both are needed so
        // the response handler can drop stale data if the buffer has moved
        // on by the time hints arrive.
        let (line_count, version) = if let Some(state) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
        {
            (
                state.buffer.line_count().unwrap_or(1000),
                state.buffer.version(),
            )
        } else {
            return;
        };
        let last_line = line_count.saturating_sub(1) as u32;
        let request_id = self.active_window_mut().next_lsp_request_id;

        // Use helper to ensure didOpen is sent before the request
        let sent = self
            .with_lsp_for_buffer(
                buffer_id,
                LspFeature::InlayHints,
                |handle, uri, _language| {
                    let result = handle.inlay_hints(
                        request_id,
                        uri.as_uri().clone(),
                        0,
                        0,
                        last_line,
                        10000,
                    );
                    if result.is_ok() {
                        tracing::info!(
                            "Requested inlay hints for {} (request_id={})",
                            uri.as_str(),
                            request_id
                        );
                    } else if let Err(e) = &result {
                        tracing::debug!("Failed to request inlay hints: {}", e);
                    }
                    result.is_ok()
                },
            )
            .unwrap_or(false);

        if sent {
            self.active_window_mut().next_lsp_request_id += 1;
            self.active_window_mut()
                .pending_inlay_hints_requests
                .insert(request_id, super::InlayHintsRequest { buffer_id, version });
        }
    }

    /// If a per-edit inlay-hints debounce has fired, send a fresh
    /// `textDocument/inlayHint` request for the scheduled buffer. Mirrors
    /// [`Window::check_diagnostic_pull_timer`]: the edit path writes the
    /// debounce slot but nothing consumed it, so hints never refreshed after
    /// an edit (sinelaw/fresh#2744). The response arrives asynchronously and
    /// its handler is version-guarded, so no redraw is triggered here.
    pub(crate) fn check_inlay_hints_timer(&mut self) {
        let Some((buffer_id, trigger_time)) = self.active_window().scheduled_inlay_hints_request
        else {
            return;
        };

        if std::time::Instant::now() < trigger_time {
            return;
        }

        self.active_window_mut().scheduled_inlay_hints_request = None;

        self.request_inlay_hints_for_buffer(buffer_id);
    }

    /// Issue a debounced folding range request if the timer has elapsed.
    pub(crate) fn maybe_request_folding_ranges_debounced(&mut self, buffer_id: BufferId) {
        let Some(ready_at) = self
            .active_window()
            .folding_ranges_debounce
            .get(&buffer_id)
            .copied()
        else {
            return;
        };
        if Instant::now() < ready_at {
            return;
        }

        self.active_window_mut()
            .folding_ranges_debounce
            .remove(&buffer_id);
        self.request_folding_ranges_for_buffer(buffer_id);
    }

    /// Request folding ranges for a buffer if supported and needed.
    pub(crate) fn request_folding_ranges_for_buffer(&mut self, buffer_id: BufferId) {
        if self
            .active_window_mut()
            .folding_ranges_in_flight
            .contains_key(&buffer_id)
        {
            return;
        }

        let Some(metadata) = self.active_window().buffer_metadata.get(&buffer_id) else {
            return;
        };
        if !metadata.lsp_enabled {
            return;
        }
        let Some(uri) = metadata.file_uri().cloned() else {
            return;
        };
        let file_path = metadata.file_path().cloned();

        let Some(language) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
            .map(|s| s.language.clone())
        else {
            return;
        };

        let __active_id = self.active_window.clone();
        // Pre-collect buffer version so we don't re-read self.buffers
        // while the &mut lsp borrow is alive.
        let __buffer_version_for_request = self
            .windows
            .get(&__active_id)
            .and_then(|w| w.buffers.get(&buffer_id))
            .map(|s| s.buffer.version())
            .unwrap_or(0);

        let Some(__win) = self.windows.get_mut(&__active_id) else {
            return;
        };
        let __next_id = &mut __win.next_lsp_request_id;
        let __pending_folding = &mut __win.pending_folding_range_requests;
        let __folding_in_flight = &mut __win.folding_ranges_in_flight;
        let lsp = &mut __win.lsp;

        if !lsp.folding_ranges_supported(&language) {
            return;
        }

        // Ensure there is a running server
        use crate::services::lsp::manager::LspSpawnResult;
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return;
        }

        let Some(sh) = lsp.handle_for_feature_mut(&language, LspFeature::FoldingRange) else {
            return;
        };
        let handle = &mut sh.handle;

        let request_id = {
            let id = *__next_id;
            *__next_id += 1;
            id
        };
        let buffer_version = __buffer_version_for_request;
        let _ = __folding_in_flight;

        match handle.folding_ranges(request_id, uri.as_uri().clone()) {
            Ok(()) => {
                __pending_folding.insert(
                    request_id,
                    super::FoldingRangeRequest {
                        buffer_id,
                        version: buffer_version,
                    },
                );
                __folding_in_flight.insert(buffer_id, (request_id, buffer_version));
            }
            Err(e) => {
                tracing::debug!("Failed to request folding ranges: {}", e);
            }
        }
    }

    /// Request semantic tokens for a specific buffer if supported and needed.
    pub(crate) fn maybe_request_semantic_tokens(&mut self, buffer_id: BufferId) {
        if !self.config.editor.enable_semantic_tokens_full {
            return;
        }

        // Avoid duplicate in-flight requests per buffer
        if self
            .active_window_mut()
            .semantic_tokens_in_flight
            .contains_key(&buffer_id)
        {
            return;
        }

        let Some(metadata) = self.active_window().buffer_metadata.get(&buffer_id) else {
            return;
        };
        if !metadata.lsp_enabled {
            return;
        }
        let Some(uri) = metadata.file_uri().cloned() else {
            return;
        };
        let file_path_for_spawn = metadata.file_path().cloned();
        // Get language from buffer state
        let Some(language) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
            .map(|s| s.language.clone())
        else {
            return;
        };

        let __active_id = self.active_window.clone();
        // Pre-extract buffer state info so we don't re-borrow self
        // while the &mut lsp borrow is alive.
        let Some((buffer_version, existing_version, previous_result_id)) = self
            .windows
            .get(&__active_id)
            .and_then(|w| w.buffers.get(&buffer_id))
            .map(|state| {
                (
                    state.buffer.version(),
                    // A stale store (server asked for a refresh) is never
                    // "already up to date", whatever its version.
                    state
                        .semantic_tokens
                        .as_ref()
                        .filter(|s| !s.stale)
                        .map(|s| s.version),
                    state
                        .semantic_tokens
                        .as_ref()
                        .and_then(|s| s.result_id.clone()),
                )
            })
        else {
            return;
        };
        if Some(buffer_version) == existing_version {
            return; // Already up to date
        }

        let Some(__win) = self.windows.get_mut(&__active_id) else {
            return;
        };
        let __next_id = &mut __win.next_lsp_request_id;
        let __pending_st = &mut __win.pending_semantic_token_requests;
        let __st_in_flight = &mut __win.semantic_tokens_in_flight;
        let lsp = &mut __win.lsp;

        // Ensure there is a running server
        use crate::services::lsp::manager::LspSpawnResult;
        if lsp.try_spawn(&language, file_path_for_spawn.as_deref()) != LspSpawnResult::Spawned {
            return;
        }

        // Check that a server actually supports full semantic tokens
        if !lsp.semantic_tokens_full_supported(&language) {
            return;
        }
        if lsp.semantic_tokens_legend(&language).is_none() {
            return;
        }

        let Some(sh) = lsp.handle_for_feature_mut(&language, LspFeature::SemanticTokens) else {
            return;
        };
        // Check capabilities on the specific server we'll send to
        let supports_delta = sh.capabilities.semantic_tokens_full_delta;
        let use_delta = previous_result_id.is_some() && supports_delta;
        let handle = &mut sh.handle;

        let request_id = {
            let id = *__next_id;
            *__next_id += 1;
            id
        };

        let request_kind = if use_delta {
            super::SemanticTokensFullRequestKind::FullDelta
        } else {
            super::SemanticTokensFullRequestKind::Full
        };

        let request_result = if use_delta {
            handle.semantic_tokens_full_delta(
                request_id,
                uri.as_uri().clone(),
                previous_result_id.unwrap(),
            )
        } else {
            handle.semantic_tokens_full(request_id, uri.as_uri().clone())
        };

        match request_result {
            Ok(_) => {
                __pending_st.insert(
                    request_id,
                    super::SemanticTokenFullRequest {
                        buffer_id,
                        version: buffer_version,
                        kind: request_kind,
                    },
                );
                __st_in_flight.insert(buffer_id, (request_id, buffer_version, request_kind));
            }
            Err(e) => {
                tracing::debug!("Failed to request semantic tokens: {}", e);
            }
        }
    }

    /// Issue a debounced full semantic token request if the timer has elapsed.
    pub(crate) fn maybe_request_semantic_tokens_full_debounced(&mut self, buffer_id: BufferId) {
        if !self.config.editor.enable_semantic_tokens_full {
            self.active_window_mut()
                .semantic_tokens_full_debounce
                .remove(&buffer_id);
            return;
        }

        let Some(ready_at) = self
            .active_window()
            .semantic_tokens_full_debounce
            .get(&buffer_id)
            .copied()
        else {
            return;
        };
        if Instant::now() < ready_at {
            return;
        }

        self.active_window_mut()
            .semantic_tokens_full_debounce
            .remove(&buffer_id);
        self.maybe_request_semantic_tokens(buffer_id);
    }

    /// Request semantic tokens for a viewport range (with padding).
    pub(crate) fn maybe_request_semantic_tokens_range(
        &mut self,
        buffer_id: BufferId,
        start_line: usize,
        end_line: usize,
    ) {
        let Some(metadata) = self.active_window().buffer_metadata.get(&buffer_id) else {
            return;
        };
        if !metadata.lsp_enabled {
            return;
        }
        let Some(uri) = metadata.file_uri().cloned() else {
            return;
        };
        let file_path = metadata.file_path().cloned();
        // Get language from buffer state
        let Some(language) = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&buffer_id)
            .map(|s| s.language.clone())
        else {
            return;
        };

        let __active_id = self.active_window.clone();
        // Single &mut on the active window — split-borrow into &mut lsp
        // and &buffers so we can use both concurrently.
        let __win = self
            .windows
            .get_mut(&__active_id)
            .expect("active window must exist");
        let __next_id = &mut __win.next_lsp_request_id;
        let __pending_st_range = &mut __win.pending_semantic_token_range_requests;
        let __st_range_in_flight = &mut __win.semantic_tokens_range_in_flight;
        let __st_range_last = &mut __win.semantic_tokens_range_last_request;
        let __st_range_applied = &__win.semantic_tokens_range_applied;
        let lsp = &mut __win.lsp;
        let __buffers_ref: &crate::app::window::WindowBuffers = &__win.buffers;

        // Ensure there is a running server
        use crate::services::lsp::manager::LspSpawnResult;
        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            return;
        }

        if !lsp.semantic_tokens_range_supported(&language) {
            // Fall back to full document tokens if no server supports range.
            self.maybe_request_semantic_tokens(buffer_id);
            return;
        }
        if lsp.semantic_tokens_legend(&language).is_none() {
            return;
        }

        let Some(sh) = lsp.handle_for_feature_mut(&language, LspFeature::SemanticTokens) else {
            return;
        };
        // The handle_for_feature_mut check ensures has_capability(SemanticTokens) which is
        // full || range. Double-check this specific server supports range.
        if !sh.capabilities.semantic_tokens_range {
            return;
        }
        let handle = &mut sh.handle;
        let Some(state) = __buffers_ref.get(&buffer_id) else {
            return;
        };

        let buffer_version = state.buffer.version();
        let mut padded_start = start_line.saturating_sub(SEMANTIC_TOKENS_RANGE_PADDING_LINES);
        let mut padded_end = end_line.saturating_add(SEMANTIC_TOKENS_RANGE_PADDING_LINES);

        if let Some(line_count) = state.buffer.line_count() {
            if line_count == 0 {
                return;
            }
            let max_line = line_count.saturating_sub(1);
            padded_start = padded_start.min(max_line);
            padded_end = padded_end.min(max_line);
        }

        let start_byte = state.buffer.line_start_offset(padded_start).unwrap_or(0);
        let end_char = state
            .buffer
            .get_line(padded_end)
            .map(|line| String::from_utf8_lossy(&line).encode_utf16().count())
            .unwrap_or(0);
        let end_byte = if state.buffer.line_start_offset(padded_end).is_some() {
            state.buffer.lsp_position_to_byte(padded_end, end_char)
        } else {
            state.buffer.len()
        };

        if start_byte >= end_byte {
            return;
        }

        let range = start_byte..end_byte;
        if let Some((in_flight_id, in_flight_start, in_flight_end, in_flight_version)) =
            __st_range_in_flight.get(&buffer_id).copied()
        {
            if in_flight_start == padded_start
                && in_flight_end == padded_end
                && in_flight_version == buffer_version
            {
                return;
            }
            if let Err(e) = handle.cancel_request(in_flight_id) {
                tracing::debug!("Failed to cancel semantic token range request: {}", e);
            }
            __pending_st_range.remove(&in_flight_id);
            __st_range_in_flight.remove(&buffer_id);
        }

        if let Some((applied_start, applied_end, applied_version)) =
            __st_range_applied.get(&buffer_id).copied()
        {
            if applied_start == padded_start
                && applied_end == padded_end
                && applied_version == buffer_version
            {
                return;
            }
        }

        let now = Instant::now();
        if let Some((last_start, last_end, last_version, last_time)) =
            __st_range_last.get(&buffer_id).copied()
        {
            if last_start == padded_start
                && last_end == padded_end
                && last_version == buffer_version
                && now.duration_since(last_time)
                    < Duration::from_millis(SEMANTIC_TOKENS_RANGE_DEBOUNCE_MS)
            {
                return;
            }
        }

        let lsp_range = lsp_types::Range {
            start: lsp_types::Position {
                line: padded_start as u32,
                character: 0,
            },
            end: lsp_types::Position {
                line: padded_end as u32,
                character: end_char as u32,
            },
        };

        let request_id = {
            let id = *__next_id;
            *__next_id += 1;
            id
        };
        let _ = __st_range_applied;

        match handle.semantic_tokens_range(request_id, uri.as_uri().clone(), lsp_range) {
            Ok(_) => {
                __pending_st_range.insert(
                    request_id,
                    SemanticTokenRangeRequest {
                        buffer_id,
                        version: buffer_version,
                        range: range.clone(),
                        start_line: padded_start,
                        end_line: padded_end,
                    },
                );
                __st_range_in_flight.insert(
                    buffer_id,
                    (request_id, padded_start, padded_end, buffer_version),
                );
                __st_range_last.insert(buffer_id, (padded_start, padded_end, buffer_version, now));
            }
            Err(e) => {
                tracing::debug!("Failed to request semantic token range: {}", e);
            }
        }
    }
}

/// The one change a fix makes when it replaces one span of a line with one
/// line of text: that span and the text. A fix that does anything else (more
/// than one edit, an edit across lines, a new line, a file operation) is not
/// one, and keeps its title.
fn single_line_replacement(ca: &lsp_types::CodeAction) -> Option<(lsp_types::Range, String)> {
    let edit = ca.edit.as_ref()?;
    let one = |edits: &[lsp_types::TextEdit]| match edits {
        [e] if e.range.start.line == e.range.end.line && !e.new_text.contains('\n') => {
            Some((e.range, e.new_text.clone()))
        }
        _ => None,
    };
    match (&edit.changes, &edit.document_changes) {
        (Some(changes), None) if changes.len() == 1 => one(changes.values().next()?),
        (None, Some(lsp_types::DocumentChanges::Edits(docs))) if docs.len() == 1 => {
            let edits: Vec<lsp_types::TextEdit> = docs[0]
                .edits
                .iter()
                .map(|e| match e {
                    lsp_types::OneOf::Left(e) => e.clone(),
                    lsp_types::OneOf::Right(a) => a.text_edit.clone(),
                })
                .collect();
            one(&edits)
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    /// A fix offered as its text is one edit within a line; any other fix
    /// keeps the server's title.
    #[test]
    fn only_a_one_line_replacement_is_offered_as_its_text() {
        use lsp_types::{CodeAction, Position, Range, TextEdit, Uri, WorkspaceEdit};
        let fix = |edits: Vec<TextEdit>| CodeAction {
            title: "Replace with: “castle”".into(),
            edit: Some(WorkspaceEdit {
                changes: Some(
                    [("file:///a.md".parse::<Uri>().unwrap(), edits)]
                        .into_iter()
                        .collect(),
                ),
                ..Default::default()
            }),
            ..Default::default()
        };
        let on = |l0, c0, l1, c1| Range::new(Position::new(l0, c0), Position::new(l1, c1));
        let word = on(2, 46, 2, 52);
        assert_eq!(
            super::single_line_replacement(&fix(vec![TextEdit::new(word, "castle".into())])),
            Some((word, "castle".to_string()))
        );
        for edits in [
            vec![TextEdit::new(on(2, 46, 3, 2), "castle".into())],
            vec![TextEdit::new(word, "castle\n".into())],
            vec![
                TextEdit::new(word, "castle".into()),
                TextEdit::new(on(4, 0, 4, 1), "x".into()),
            ],
        ] {
            assert_eq!(super::single_line_replacement(&fix(edits)), None);
        }
        let titled = CodeAction {
            title: "Organize imports".into(),
            ..Default::default()
        };
        assert_eq!(super::single_line_replacement(&titled), None);
    }

    use crate::model::filesystem::Canonical;
    use crate::model::filesystem::StdFileSystem;
    use std::sync::Arc;

    fn test_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
        Arc::new(StdFileSystem)
    }
    use super::{lsp_range_contains, lsp_range_overlaps, Editor};

    /// A language server's edit is made step by step as every client makes
    /// it: the files it creates and renames by the workspace server (the
    /// buffers of a renamed file follow), the documents between them edited
    /// here; one that deletes a file is refused whole.
    #[test]
    fn a_workspace_edit_makes_its_files_through_the_workspace_server() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        std::fs::write(root.join("old.rs"), "old\n").unwrap();
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let mut ed = Editor::for_test(
            fresh_editor_core::config::Config::default(),
            80,
            24,
            Some(root.clone()),
            crate::workspace_server::editor_client::start_server(&dirs.data_dir),
            dirs,
            crate::view::color_support::ColorCapability::TrueColor,
            test_fs(),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap();
        let old = ed.open_file(&root.join("old.rs")).unwrap();
        let uri = |name: &str| fresh_core::file_uri::path_to_lsp_uri(&root.join(name)).unwrap();
        let at_start = serde_json::json!({"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}});
        let edit = |e: serde_json::Value| -> lsp_types::WorkspaceEdit {
            serde_json::from_value(e).unwrap()
        };

        let applied = ed
            .apply_workspace_edit(edit(serde_json::json!({"documentChanges": [
                {"kind": "create", "uri": uri("new.rs")},
                {"textDocument": {"uri": uri("new.rs"), "version": null}, "edits": [{"range": at_start, "newText": "made\n"}]},
                {"kind": "rename", "oldUri": uri("old.rs"), "newUri": uri("sub/moved.rs")},
            ]})))
            .unwrap();
        assert_eq!((applied.changes, applied.refused), (3, 0));
        assert!(root.join("sub/moved.rs").exists() && !root.join("old.rs").exists());
        assert_eq!(
            ed.buffers().get(&old).and_then(|s| s.buffer.file_path()),
            Some(root.join("sub/moved.rs").as_path()),
            "the renamed file's buffer follows it"
        );
        let made = ed
            .buffers()
            .iter()
            .find(|(_, s)| s.buffer.file_path() == Some(root.join("new.rs").as_path()))
            .map(|(_, s)| s.buffer.to_string().unwrap_or_default());
        assert_eq!(made.as_deref(), Some("made\n"));

        let applied = ed
            .apply_workspace_edit(edit(serde_json::json!({"documentChanges": [
                {"kind": "create", "uri": uri("x.rs")},
                {"kind": "delete", "uri": uri("new.rs")},
            ]})))
            .unwrap();
        assert_eq!((applied.changes, applied.refused), (0, 1));
        assert!(!root.join("x.rs").exists() && root.join("new.rs").exists());
    }

    /// A rename (any workspace edit) that touches a file another workspace
    /// has open is refused whole: nothing is applied, in that workspace's
    /// buffer or here, and the user stays where they are.
    #[test]
    fn a_workspace_edit_touching_another_workspaces_file_is_refused_whole() {
        let temp = tempfile::TempDir::new().unwrap();
        let dir_context = crate::config_io::DirectoryContext::for_testing(temp.path());
        let mut editor = crate::app::Editor::new(
            crate::config::Config::default(),
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_fs(),
        )
        .unwrap();
        let file = |name: &str| {
            let path = temp.path().join(name);
            std::fs::write(&path, "one\n").unwrap();
            path.canonical().unwrap()
        };
        let (here, there) = (file("here.rs"), file("there.rs"));
        let home = editor.active_window_id();
        editor.open_file(&here).unwrap();
        let other_root = temp.path().join("other");
        std::fs::create_dir(&other_root).unwrap();
        let other = editor.create_window_at(other_root, "other".to_string());
        editor.set_active_window(other.clone());
        editor.open_file(&there).unwrap();
        editor.set_active_window(home.clone());

        let edit_for = |path: &std::path::Path| {
            let uri = crate::services::lsp::manager::path_to_uri(
                fresh_editor_core::model::host_path::PathStyle::host(),
                path,
            )
            .unwrap();
            (
                uri,
                vec![lsp_types::TextEdit::new(
                    range(0, 0, 0, 3),
                    "TWO".to_string(),
                )],
            )
        };
        let edit = lsp_types::WorkspaceEdit {
            changes: Some([edit_for(&here), edit_for(&there)].into_iter().collect()),
            ..Default::default()
        };
        let applied = editor.apply_workspace_edit(edit).unwrap();

        assert_eq!(applied.changes, 0);
        assert_eq!(editor.active_window_id(), home);
        for window in [home, other] {
            for (_, state) in editor.windows[&window].buffers.iter() {
                assert!(
                    !state.buffer.to_string().unwrap_or_default().contains("TWO"),
                    "part of a refused edit was applied"
                );
            }
        }
    }

    fn range(sl: u32, sc: u32, el: u32, ec: u32) -> lsp_types::Range {
        lsp_types::Range {
            start: lsp_types::Position {
                line: sl,
                character: sc,
            },
            end: lsp_types::Position {
                line: el,
                character: ec,
            },
        }
    }

    #[test]
    fn test_lsp_range_contains_inclusive_start_exclusive_end() {
        let r = range(3, 10, 3, 20);
        // Before start
        assert!(!lsp_range_contains(&r, 3, 9));
        assert!(!lsp_range_contains(&r, 2, 50));
        // At start (inclusive)
        assert!(lsp_range_contains(&r, 3, 10));
        // Inside
        assert!(lsp_range_contains(&r, 3, 15));
        // Just before end (inclusive)
        assert!(lsp_range_contains(&r, 3, 19));
        // At end (exclusive)
        assert!(!lsp_range_contains(&r, 3, 20));
        // After end
        assert!(!lsp_range_contains(&r, 3, 21));
        assert!(!lsp_range_contains(&r, 4, 0));
    }

    #[test]
    fn test_lsp_range_contains_multiline() {
        let r = range(2, 5, 4, 3);
        // Line before start
        assert!(!lsp_range_contains(&r, 1, 100));
        // On start line, before start character
        assert!(!lsp_range_contains(&r, 2, 4));
        // On start line, at start character (inclusive)
        assert!(lsp_range_contains(&r, 2, 5));
        // Interior line — any character is inside.
        assert!(lsp_range_contains(&r, 3, 0));
        assert!(lsp_range_contains(&r, 3, 9999));
        // End line, before end character (inclusive)
        assert!(lsp_range_contains(&r, 4, 2));
        // End line, at end character (exclusive)
        assert!(!lsp_range_contains(&r, 4, 3));
        // Line after end
        assert!(!lsp_range_contains(&r, 5, 0));
    }

    #[test]
    fn test_lsp_range_contains_zero_length_matches_anchor_only() {
        // Point diagnostic: start == end.
        let r = range(7, 4, 7, 4);
        assert!(lsp_range_contains(&r, 7, 4));
        assert!(!lsp_range_contains(&r, 7, 3));
        assert!(!lsp_range_contains(&r, 7, 5));
        assert!(!lsp_range_contains(&r, 6, 4));
        assert!(!lsp_range_contains(&r, 8, 4));
    }

    #[test]
    fn test_lsp_range_overlaps_point_cursor_in_diagnostic_range() {
        // Diagnostic at line 3, cols 10..20. A zero-width cursor anywhere
        // inside (including at start) overlaps; just outside does not.
        let diag = range(3, 10, 3, 20);
        // Cursor on the start anchor.
        assert!(lsp_range_overlaps(&diag, 3, 10, 3, 10));
        // Cursor inside.
        assert!(lsp_range_overlaps(&diag, 3, 15, 3, 15));
        // Cursor at exclusive end — not contained.
        assert!(!lsp_range_overlaps(&diag, 3, 20, 3, 20));
        // Cursor before start.
        assert!(!lsp_range_overlaps(&diag, 3, 9, 3, 9));
        // Cursor on a different line.
        assert!(!lsp_range_overlaps(&diag, 4, 15, 4, 15));
    }

    #[test]
    fn test_lsp_range_overlaps_selection_intersects_diagnostic() {
        // Diagnostic at line 3, cols 10..20.
        let diag = range(3, 10, 3, 20);
        // Selection entirely inside diag.
        assert!(lsp_range_overlaps(&diag, 3, 12, 3, 18));
        // Selection straddling the start of diag.
        assert!(lsp_range_overlaps(&diag, 3, 5, 3, 15));
        // Selection straddling the end of diag.
        assert!(lsp_range_overlaps(&diag, 3, 15, 3, 25));
        // Selection entirely covering diag.
        assert!(lsp_range_overlaps(&diag, 3, 0, 3, 30));
        // Selection adjacent before (touches at start, half-open end).
        assert!(!lsp_range_overlaps(&diag, 3, 0, 3, 10));
        // Selection adjacent after (starts at exclusive end of diag).
        assert!(!lsp_range_overlaps(&diag, 3, 20, 3, 30));
        // Selection on the wrong line.
        assert!(!lsp_range_overlaps(&diag, 4, 0, 4, 100));
    }

    #[test]
    fn test_lsp_range_overlaps_point_diagnostic_within_selection() {
        // Point-style diagnostic at line 3, col 10.
        let diag = range(3, 10, 3, 10);
        // Selection covering the point.
        assert!(lsp_range_overlaps(&diag, 3, 5, 3, 15));
        // Selection starting at the point (half-open includes start).
        assert!(lsp_range_overlaps(&diag, 3, 10, 3, 15));
        // Selection ending at the point (half-open excludes end).
        assert!(!lsp_range_overlaps(&diag, 3, 0, 3, 10));
        // Zero-width cursor on the exact anchor.
        assert!(lsp_range_overlaps(&diag, 3, 10, 3, 10));
        // Zero-width cursor not on the anchor.
        assert!(!lsp_range_overlaps(&diag, 3, 9, 3, 9));
    }

    #[test]
    fn test_lsp_range_overlaps_multiline() {
        // Diagnostic spans line 2 col 5 through line 4 col 3.
        let diag = range(2, 5, 4, 3);
        // Cursor on an interior line, anywhere.
        assert!(lsp_range_overlaps(&diag, 3, 0, 3, 0));
        // Selection crossing line boundary into the diagnostic.
        assert!(lsp_range_overlaps(&diag, 1, 0, 2, 6));
        // Selection that starts at the exclusive end of the diagnostic — no overlap.
        assert!(!lsp_range_overlaps(&diag, 4, 3, 4, 10));
        // Selection entirely after the diagnostic.
        assert!(!lsp_range_overlaps(&diag, 5, 0, 5, 10));
    }

    use crate::model::buffer::Buffer;
    use crate::state::EditorState;
    use crate::view::virtual_text::VirtualTextPosition;
    use lsp_types::{InlayHint, InlayHintKind, InlayHintLabel, Position};

    fn make_hint(line: u32, character: u32, label: &str, kind: Option<InlayHintKind>) -> InlayHint {
        InlayHint {
            position: Position { line, character },
            label: InlayHintLabel::String(label.to_string()),
            kind,
            text_edits: None,
            tooltip: None,
            padding_left: None,
            padding_right: None,
            data: None,
        }
    }

    #[test]
    fn test_inlay_hint_inserts_before_character() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("ab");

        if !state.buffer.is_empty() {
            state.marker_list.adjust_for_insert(0, state.buffer.len());
        }

        let hints = vec![make_hint(0, 1, ": i32", Some(InlayHintKind::TYPE))];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);

        let lookup = state.virtual_texts.build_lookup(0, state.buffer.len());
        let vtexts = lookup.get(&1).expect("expected hint at byte offset 1");
        assert_eq!(vtexts.len(), 1);
        assert_eq!(vtexts[0].text, ": i32");
        assert_eq!(vtexts[0].position, VirtualTextPosition::BeforeChar);
    }

    #[test]
    fn test_inlay_hint_at_eof_renders_after_last_char() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("ab");

        if !state.buffer.is_empty() {
            state.marker_list.adjust_for_insert(0, state.buffer.len());
        }

        let hints = vec![make_hint(0, 2, ": i32", Some(InlayHintKind::TYPE))];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);

        let lookup = state.virtual_texts.build_lookup(0, state.buffer.len());
        let vtexts = lookup.get(&1).expect("expected hint anchored to last byte");
        assert_eq!(vtexts.len(), 1);
        assert_eq!(vtexts[0].text, ": i32");
        assert_eq!(vtexts[0].position, VirtualTextPosition::AfterChar);
    }

    #[test]
    fn test_inlay_hint_empty_buffer_is_ignored() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("");

        let hints = vec![make_hint(0, 0, ": i32", Some(InlayHintKind::TYPE))];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);

        assert!(state.virtual_texts.is_empty());
    }

    #[test]
    fn test_inlay_hint_uses_theme_key_for_foreground() {
        // Verify that apply_inlay_hints_to_state stores the theme key so
        // hints follow the active theme rather than a hardcoded color.
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("ab");

        if !state.buffer.is_empty() {
            state.marker_list.adjust_for_insert(0, state.buffer.len());
        }

        let hints = vec![make_hint(0, 1, ": i32", Some(InlayHintKind::TYPE))];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);

        let lookup = state.virtual_texts.build_lookup(0, state.buffer.len());
        let vtexts = lookup.get(&1).expect("expected hint at byte offset 1");
        assert_eq!(
            vtexts[0].fg_theme_key.as_deref(),
            Some("editor.line_number_fg")
        );
        assert_eq!(vtexts[0].bg_theme_key, None);
    }

    #[test]
    fn test_inlay_hint_removed_when_its_range_is_deleted() {
        // Regression: deleting a range that covers the anchor byte of an
        // inlay hint used to leave the hint visible (the marker snapped to
        // the deletion start). apply_delete now calls
        // virtual_texts.remove_in_range before adjusting markers, so the
        // hint vanishes immediately. A future LSP refresh can repopulate
        // hints elsewhere.
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("let x = 42;");
        state.marker_list.adjust_for_insert(0, state.buffer.len());

        // Hint anchored at byte 5 (after "let x" -> rendered before '=').
        let hints = vec![make_hint(0, 5, ": i32", Some(InlayHintKind::TYPE))];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);
        assert_eq!(state.virtual_texts.len(), 1);

        // Simulate user deleting "x = 42" (bytes 4..10, half-open) — the
        // hint anchor at byte 5 is inside this range.
        let removed = state.virtual_texts.remove_in_range(4, 10);
        assert_eq!(removed, 1, "hint inside deleted range must be removed");
        assert!(state.virtual_texts.is_empty());
    }

    #[test]
    fn test_marker_delete_after_repeat_clear_recreate() {
        // Regression: simulates what apply_inlay_hints_to_state does on
        // every LSP refresh — clear every virtual_text's marker then
        // recreate markers at fresh positions. After a few rounds,
        // delete one marker and adjust for a deletion and check the
        // remaining markers' positions.
        use crate::view::virtual_text::{VirtualTextManager, VirtualTextPosition};
        use ratatui::style::Style;

        let mut vtexts = VirtualTextManager::new();

        // Initial marker layout at six positions (same as the e2e test).
        let positions = [200usize, 401, 602, 803, 1205, 1406];
        for &p in &positions {
            vtexts.add(
                p,
                format!("hint-at-{p}"),
                Style::default(),
                VirtualTextPosition::BeforeChar,
                0,
            );
        }

        // Simulate a couple of clear/recreate cycles (each LSP refresh
        // goes through this exact path via apply_inlay_hints_to_state).
        for _ in 0..3 {
            vtexts.clear();
            for &p in &positions {
                vtexts.add(
                    p,
                    format!("hint-at-{p}"),
                    Style::default(),
                    VirtualTextPosition::BeforeChar,
                    0,
                );
            }
        }

        // remove_in_range + adjust_for_delete equivalent to apply_delete.
        let removed = vtexts.remove_in_range(1005, 1206);
        assert_eq!(
            removed, 1,
            "exactly one marker inside [1005, 1206) should be removed"
        );
        vtexts.adjust_for_delete(1005, 201);

        let lookup = vtexts.build_lookup(0, 10_000);
        let mut positions: Vec<usize> = lookup.keys().copied().collect();
        positions.sort();
        assert_eq!(
            positions,
            vec![200, 401, 602, 803, 1205],
            "after delete+adjust, expected marker byte positions {:?}, got {:?}",
            vec![200, 401, 602, 803, 1205],
            positions
        );
    }

    #[test]
    fn test_marker_delete_then_adjust_preserves_last_marker_position() {
        // Regression for the user-observed flip of an end-of-line inlay
        // hint to the start of its line after a nearby line is deleted.
        //
        // Scenario (real numbers from the failing e2e test): six markers
        // at byte offsets that correspond to the `\n` of each line,
        // then delete-one-marker (simulating remove_in_range on the
        // line being deleted) followed by adjust_for_delete on the
        // remaining markers.
        //
        // The last marker (at byte 1406) should end up at byte 1205
        // after subtracting the 201-byte deleted range. Observed bug:
        // it ends up at byte 1005 (the deletion start) — exactly as
        // though the delta were applied twice.
        use fresh_markers::marker::MarkerList;

        let mut markers = MarkerList::new();
        let m0 = markers.create(200);
        let m1 = markers.create(401);
        let m2 = markers.create(602);
        let m3 = markers.create(803);
        let m5 = markers.create(1205);
        let m6 = markers.create(1406);

        // Simulate remove_in_range removing marker m5 inside [1005, 1206).
        markers.delete(m5);

        // Now simulate adjust_for_delete over that range.
        markers.adjust_for_delete(1005, 201);

        assert_eq!(markers.get_position(m0), Some(200), "m0 unchanged");
        assert_eq!(markers.get_position(m1), Some(401), "m1 unchanged");
        assert_eq!(markers.get_position(m2), Some(602), "m2 unchanged");
        assert_eq!(markers.get_position(m3), Some(803), "m3 unchanged");
        assert_eq!(
            markers.get_position(m6),
            Some(1205),
            "m6 must shift from 1406 to 1205 (1406 - 201), not be clamped to delete-start 1005"
        );
    }

    #[test]
    fn test_inlay_hint_outside_deletion_survives() {
        // Anchors outside the deleted range must not be collateral damage.
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer = Buffer::from_str_test("let x = 42; let y = 0;");
        state.marker_list.adjust_for_insert(0, state.buffer.len());

        let hints = vec![
            make_hint(0, 5, ": i32", Some(InlayHintKind::TYPE)), // byte 5 - inside deletion
            make_hint(0, 17, ": i32", Some(InlayHintKind::TYPE)), // byte 17 - outside
        ];
        Editor::apply_inlay_hints_to_state(&mut state, &hints);
        assert_eq!(state.virtual_texts.len(), 2);

        let removed = state.virtual_texts.remove_in_range(4, 10);
        assert_eq!(removed, 1);
        assert_eq!(state.virtual_texts.len(), 1);
    }

    #[test]
    fn test_space_doc_paragraphs_inserts_blank_lines() {
        use super::space_doc_paragraphs;

        // Single newlines become double newlines
        let input = "sep\n  description.\nend\n  another.";
        let result = space_doc_paragraphs(input);
        assert_eq!(result, "sep\n\n  description.\n\nend\n\n  another.");
    }

    #[test]
    fn test_space_doc_paragraphs_preserves_existing_blank_lines() {
        use super::space_doc_paragraphs;

        // Already-double newlines stay double (not quadrupled)
        let input = "First paragraph.\n\nSecond paragraph.";
        let result = space_doc_paragraphs(input);
        assert_eq!(result, "First paragraph.\n\nSecond paragraph.");
    }

    #[test]
    fn test_space_doc_paragraphs_plain_text() {
        use super::space_doc_paragraphs;

        let input = "Just a single line of docs.";
        let result = space_doc_paragraphs(input);
        assert_eq!(result, "Just a single line of docs.");
    }

    fn timer_test_editor() -> Editor {
        use crate::config::Config;
        use crate::config_io::DirectoryContext;
        let temp = tempfile::tempdir().unwrap();
        let dir_context = DirectoryContext::for_testing(temp.path());
        // Keep the temp dir alive for the editor's lifetime.
        std::mem::forget(temp);
        let mut config = Config::default();
        config.editor.enable_inlay_hints = true;
        Editor::for_test(
            config,
            80,
            24,
            None,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            Arc::new(StdFileSystem),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap()
    }

    #[test]
    fn test_check_inlay_hints_timer_fires_and_clears_slot_after_deadline() {
        // With the debounce slot's deadline already in the past, the consumer
        // must clear the slot (the request is dispatched, but arrives async).
        let mut editor = timer_test_editor();
        let buffer_id = editor.active_buffer();
        editor.active_window_mut().scheduled_inlay_hints_request = Some((
            buffer_id,
            std::time::Instant::now() - std::time::Duration::from_millis(1),
        ));

        editor.check_inlay_hints_timer();

        assert!(
            editor
                .active_window()
                .scheduled_inlay_hints_request
                .is_none(),
            "consumer should clear the debounce slot after the deadline passes"
        );
    }

    #[test]
    fn test_check_inlay_hints_timer_noop_before_deadline() {
        // A future deadline must be left untouched so the debounce actually
        // debounces instead of firing on the first idle tick.
        let mut editor = timer_test_editor();
        let buffer_id = editor.active_buffer();
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(60);
        editor.active_window_mut().scheduled_inlay_hints_request = Some((buffer_id, deadline));

        editor.check_inlay_hints_timer();

        assert_eq!(
            editor.active_window().scheduled_inlay_hints_request,
            Some((buffer_id, deadline)),
            "consumer must be a no-op while the deadline is still in the future"
        );
    }
}
