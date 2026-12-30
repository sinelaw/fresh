//! Miscellaneous input helpers on `Editor`.
//!
//! Tab navigation (switch_to_previous_tab, start_switch_to_tab_prompt),
//! character insertion (handle_insert_char_prompt, handle_insert_char_editor,
//! apply_action_as_events), cursor-movement tracking
//! (track_cursor_movement), and composite-buffer key routing
//! (try_route_composite_key). Small helpers grouped here so input.rs can
//! contain only the central key/action dispatch.

use anyhow::Result as AnyhowResult;
use fresh_i18n::t;

use crate::input::keybindings::Action;
use crate::model::event::{BufferId, Event};
use crate::view::prompt::PromptType;

use super::Editor;

impl Editor {
    /// Refuse the current operation when the active buffer is read-only.
    ///
    /// Returns `true` after posting the standard "Editing disabled" status
    /// message — callers should `return Ok(())` immediately. Centralised so
    /// every mutation entry point (Replace, FormatBuffer, ShellCommandReplace,
    /// …) enforces the same contract instead of hand-rolling the check.
    pub(super) fn refuse_if_editing_disabled(&mut self) -> bool {
        if self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            true
        } else {
            false
        }
    }

    /// Switch to the previously active tab in the current split.
    /// Handles both buffer tabs and group tabs via the focus-history LRU.
    pub(super) fn switch_to_previous_tab(&mut self) {
        use crate::view::split::TabTarget;
        let active_split = self.active_window().split_manager().active_split();
        let previous_tab = self
            .active_window()
            .split_view_states()
            .get(&active_split)
            .and_then(|vs| vs.previous_tab());

        match previous_tab {
            Some(TabTarget::Buffer(prev_id)) => {
                let is_valid = self
                    .active_window()
                    .split_view_states()
                    .get(&active_split)
                    .is_some_and(|vs| vs.has_buffer(prev_id));

                if is_valid && prev_id != self.active_buffer() {
                    self.active_window_mut()
                        .position_history
                        .commit_pending_movement();
                    let cursors = self.active_cursors();
                    let position = cursors.primary().position;
                    let anchor = cursors.primary().anchor;
                    let active_buffer_id = self.active_buffer();
                    let ph = &mut self.active_window_mut().position_history;
                    ph.record_movement(active_buffer_id, position, anchor);
                    ph.commit_pending_movement();
                    self.set_active_buffer(prev_id);
                } else if !is_valid {
                    self.set_status_message(t!("status.previous_tab_closed").to_string());
                }
            }
            Some(TabTarget::Group(leaf_id)) => {
                if self.active_window().grouped_subtrees.contains_key(&leaf_id) {
                    self.activate_group_tab(active_split, leaf_id);
                } else {
                    self.set_status_message(t!("status.previous_tab_closed").to_string());
                }
            }
            None => {
                self.set_status_message(t!("status.no_previous_tab").to_string());
            }
        }
    }

    /// Start the switch-to-tab-by-name prompt with suggestions from open buffers
    pub(super) fn start_switch_to_tab_prompt(&mut self) {
        let active_split = self.active_window().split_manager().active_split();
        let open_buffers: Vec<BufferId> =
            if let Some(view_state) = self.active_window().split_view_states().get(&active_split) {
                view_state.buffer_tab_ids_vec()
            } else {
                return;
            };

        if open_buffers.is_empty() {
            self.set_status_message(t!("status.no_tabs_in_split").to_string());
            return;
        }

        // Find the current buffer's index
        let current_index = open_buffers
            .iter()
            .position(|&id| id == self.active_buffer())
            .unwrap_or(0);

        let suggestions: Vec<crate::input::commands::Suggestion> = open_buffers
            .iter()
            .map(|&buffer_id| {
                let display_name = self
                    .active_window()
                    .buffer_metadata
                    .get(&buffer_id)
                    .map(|m| m.display_name.clone())
                    .unwrap_or_else(|| format!("Buffer {:?}", buffer_id));

                let is_current = buffer_id == self.active_buffer();
                let is_modified = self
                    .buffers()
                    .get(&buffer_id)
                    .is_some_and(|b| b.buffer.is_modified());

                let description = match (is_current, is_modified) {
                    (true, true) => Some(t!("prompt.current_modified").to_string()),
                    (true, false) => Some(t!("prompt.current").to_string()),
                    (false, true) => Some(t!("prompt.modified").to_string()),
                    (false, false) => None,
                };

                crate::input::commands::Suggestion {
                    id: buffer_id.0.to_string(),
                    description_spans: None,
                    text: display_name,
                    description,
                    value: Some(buffer_id.0.to_string()),
                    disabled: false,
                    keybinding: None,
                    source: None,
                }
            })
            .collect();

        self.set_prompt(crate::view::prompt::Prompt::with_suggestions(
            t!("prompt.label.switch_tab").to_string(),
            PromptType::SwitchToTab,
            suggestions,
        ));

        if let Some(prompt) = self.active_window_mut().prompt.as_mut() {
            if !prompt.suggestions.is_empty() {
                prompt.select_suggestion(Some(current_index));
            }
        }
    }

    /// Switch to a tab by its BufferId
    pub(crate) fn switch_to_tab(&mut self, buffer_id: BufferId) {
        // Verify the buffer exists and is open in the current split
        let active_split = self.active_window().split_manager().active_split();
        let is_valid = self
            .active_window()
            .split_view_states()
            .get(&active_split)
            .is_some_and(|vs| vs.has_buffer(buffer_id));

        if !is_valid {
            self.set_status_message(t!("status.tab_not_found").to_string());
            return;
        }

        if buffer_id != self.active_buffer() {
            // Save current position before switching
            self.active_window_mut()
                .position_history
                .commit_pending_movement();

            let cursors = self.active_cursors();
            let position = cursors.primary().position;
            let anchor = cursors.primary().anchor;
            let active_buffer_id = self.active_buffer();
            let ph = &mut self.active_window_mut().position_history;
            ph.record_movement(active_buffer_id, position, anchor);
            ph.commit_pending_movement();

            self.set_active_buffer(buffer_id);
        }
    }

    /// Handle character insertion in prompt mode.
    pub(super) fn handle_insert_char_prompt(&mut self, c: char) -> AnyhowResult<()> {
        // Check if this is the query-replace confirmation prompt
        if let Some(ref prompt) = self.active_window_mut().prompt {
            if prompt.prompt_type == PromptType::QueryReplaceConfirm {
                return self.handle_interactive_replace_key(c);
            }
        }

        // Reset history navigation when user starts typing
        // This allows them to press Up to get back to history items
        // Reset history navigation when typing in a prompt
        if let Some(ref prompt) = self.active_window_mut().prompt {
            if let Some(key) = Self::prompt_type_to_history_key(&prompt.prompt_type) {
                if let Some(history) = self.active_window_mut().prompt_histories.get_mut(&key) {
                    history.reset_navigation();
                }
            }
        }

        if let Some(prompt) = self.prompt_mut() {
            // Use insert_str to properly handle selection deletion
            let s = c.to_string();
            prompt.insert_str(&s);
        }
        self.update_prompt_suggestions();
        Ok(())
    }

    /// Handle character insertion in normal editor mode.
    pub(super) fn handle_insert_char_editor(&mut self, c: char) -> AnyhowResult<()> {
        // Check if editing is disabled (show_cursors = false)
        if self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            return Ok(());
        }

        // Cancel any pending LSP requests since the text is changing
        self.active_window_mut().cancel_pending_lsp_requests();
        self.clear_ghost_text();

        if let Some(events) = self
            .active_window_mut()
            .action_to_events(Action::InsertChar(c))
        {
            if events.len() > 1 {
                // Multi-cursor: use optimized bulk edit (O(n) instead of O(n²)).
                // A cursor-only list — every cursor stepping over an existing
                // closing delimiter — is applied as one Batch in there rather
                // than dropped. See `apply_events_as_bulk_edit`.
                let description = format!("Insert '{}'", c);
                if let Some(applied) = self.apply_events_as_bulk_edit(events, description) {
                    self.active_event_log_mut().append(applied);
                }
            } else {
                // Single cursor - apply normally. Typed, so a run of it is
                // undone a word at a time (`EventLog::append_typed`).
                for event in events {
                    self.active_event_log_mut().append_typed(event.clone());
                    self.apply_event_to_active_buffer(&event);
                }
            }
        }

        // Auto-trigger signature help on '(' and ','
        if c == '(' || c == ',' {
            self.request_signature_help();
        }

        // Auto-trigger completion on trigger characters
        self.maybe_trigger_completion(c);

        Ok(())
    }

    /// Apply an action by converting it to events.
    ///
    /// This is the catch-all handler for actions that can be converted to buffer events
    /// (cursor movements, text edits, etc.). It handles batching for multi-cursor,
    /// position history tracking, and editing permission checks.
    pub(super) fn apply_action_as_events(&mut self, action: Action) -> AnyhowResult<()> {
        // Check if active buffer is a composite buffer - handle scroll/movement specially
        let buffer_id = self.active_buffer();
        if self.active_window().is_composite_buffer(buffer_id) {
            if let Some(_handled) = self.handle_composite_action(buffer_id, &action) {
                return Ok(());
            }
        }

        // Get description before moving action
        let action_description = format!("{:?}", action);

        if let Some(events) = self.active_window_mut().action_to_events(action) {
            self.apply_action_events(events, action_description);
        }

        Ok(())
    }

    /// `Action::InsertLineBelow` (vi's `o`): each cursor to its line's end,
    /// then Enter there with [`RuleReach::InsertOnly`], so an empty list item
    /// is continued rather than cleared.
    ///
    /// [`RuleReach::InsertOnly`]: fresh_core::edit_rules::RuleReach::InsertOnly
    pub(super) fn insert_line_below(&mut self) -> AnyhowResult<()> {
        use fresh_core::edit_rules::RuleReach;
        if self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            return Ok(());
        }
        let moves = self.active_window_mut().line_end_moves();
        self.apply_action_events(moves, format!("{:?}", Action::InsertLineBelow));
        let prev = std::mem::replace(
            &mut self.active_window_mut().edit_rule_reach,
            RuleReach::InsertOnly,
        );
        let result = self.apply_action_as_events(Action::InsertNewline);
        self.active_window_mut().edit_rule_reach = prev;
        result
    }

    /// Apply the events an action converted to (see
    /// [`Self::apply_action_as_events`]).
    fn apply_action_events(&mut self, events: Vec<Event>, action_description: String) {
        // Refuse the action if it would mutate a read-only buffer.
        // Checking at the event level (rather than maintaining a hand-
        // written allowlist of "editing" actions) catches every action
        // that produces Insert/Delete, including SortLines, OpenLine,
        // case transforms, and anything added in the future.
        let has_buffer_mods = events
            .iter()
            .any(|e| matches!(e, Event::Insert { .. } | Event::Delete { .. }));
        if has_buffer_mods && self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            return;
        }

        if events.len() > 1 {
            // Multi-cursor buffer edit: use optimized bulk edit (O(n)
            // instead of O(n²)). A cursor-only list becomes one Batch for
            // atomic undo inside the same call.
            if let Some(applied) =
                self.apply_events_as_bulk_edit(events.clone(), action_description)
            {
                self.active_event_log_mut().append(applied);
            }

            // Track position history for all events
            for event in &events {
                self.track_cursor_movement(event);
            }
        } else {
            // Single cursor - apply normally
            for event in events {
                self.log_and_apply_event(&event);
                self.track_cursor_movement(&event);
            }
        }
    }

    /// Track cursor movement in position history if applicable.
    pub(super) fn track_cursor_movement(&mut self, event: &Event) {
        if self.active_window().in_navigation {
            return;
        }

        // A cursor added by an Alt-click lands where the click was, just as
        // a moved one does.
        let target = match event {
            Event::MoveCursor {
                new_position,
                new_anchor,
                ..
            } => Some((new_position, new_anchor)),
            Event::AddCursor {
                position, anchor, ..
            } => Some((position, anchor)),
            _ => None,
        };
        if let Some((new_position, new_anchor)) = target {
            let buffer_id = self.active_buffer();
            self.active_window_mut().position_history.record_movement(
                buffer_id,
                *new_position,
                *new_anchor,
            );
        }
    }

    /// Route a key event through the CompositeInputRouter for a composite
    /// buffer.  Returns `Some(Ok(()))` if the event was handled,
    /// `None` if the router returned `Unhandled` (let fallthrough continue).
    pub(super) fn try_route_composite_key(
        &mut self,
        split_id: crate::model::event::LeafId,
        buffer_id: crate::model::event::BufferId,
        key_event: &crossterm::event::KeyEvent,
    ) -> Option<AnyhowResult<()>> {
        use crate::input::composite_router::{
            CompositeInputRouter, Direction, RoutedEvent, ScrollAction,
        };

        let composite = self.active_window().composite_buffers.get(&buffer_id)?;
        let view_state = self
            .active_window()
            .composite_view_states
            .get(&(split_id, buffer_id))?;

        match CompositeInputRouter::route_key_event(composite, view_state, key_event) {
            RoutedEvent::Unhandled => None,

            RoutedEvent::CompositeScroll(action) => {
                let delta = match action {
                    ScrollAction::Up(n) => -(n as isize),
                    ScrollAction::Down(n) => n as isize,
                };
                self.active_window_mut()
                    .composite_scroll(split_id, buffer_id, delta);
                Some(Ok(()))
            }

            RoutedEvent::SwitchPane(dir) => {
                match dir {
                    Direction::Next => self
                        .active_window_mut()
                        .composite_focus_next(split_id, buffer_id),
                    Direction::Prev => self
                        .active_window_mut()
                        .composite_focus_prev(split_id, buffer_id),
                }
                Some(Ok(()))
            }
        }
    }
}
