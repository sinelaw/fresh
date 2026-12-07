//! Undo and redo action handlers.

use super::Editor;
use fresh_i18n::t;

impl Editor {
    /// Handle Undo action - revert the last edit operation.
    pub fn handle_undo(&mut self) {
        if self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            return;
        }

        let event_log = self.active_event_log_mut();
        let before_idx = event_log.current_index();
        let can_undo = event_log.can_undo();
        let events = event_log.undo();
        let after_idx = self.active_event_log().current_index();

        tracing::debug!(
            "Undo: before_idx={}, after_idx={}, can_undo={}, events_count={}",
            before_idx,
            after_idx,
            can_undo,
            events.len()
        );

        // Apply all inverse events collected during undo.
        // Each event may carry displaced markers that need restoration after apply.
        for (event, displaced_markers) in &events {
            self.apply_event_to_active_buffer(event);

            // Restore displaced markers from LogEntry (for single Delete events).
            // Skip for BulkEdit — they handle displaced markers internally
            // in state.apply(BulkEdit) via the Event's own displaced_markers field.
            if !displaced_markers.is_empty()
                && !matches!(event, crate::model::event::Event::BulkEdit { .. })
            {
                self.active_state_mut()
                    .restore_displaced_markers(displaced_markers);
            }
        }

        // Update modified status based on event log position
        self.active_window_mut().update_modified_from_event_log();
        if !events.is_empty() {
            self.clear_edit_report();
        }
    }

    /// Drop a status message that reported an edit ("Pasted", "Cut"), once
    /// undo or redo has moved the buffer away from the state it described.
    ///
    /// Only those exact messages are cleared, as `cancel_wave_animation`
    /// clears only its own: anything else in the status bar reports something
    /// an undo does not take back.
    fn clear_edit_report(&mut self) {
        let reports = [
            t!("clipboard.pasted").to_string(),
            t!("clipboard.cut").to_string(),
            t!("clipboard.cut_line").to_string(),
        ];
        let w = self.active_window_mut();
        if w.status_message
            .as_ref()
            .is_some_and(|m| reports.contains(m))
        {
            w.clear_status_message();
        }
    }

    /// Handle Redo action - reapply an undone edit operation.
    pub fn handle_redo(&mut self) {
        if self.active_window().is_editing_disabled() {
            self.set_status_message(t!("buffer.editing_disabled").to_string());
            return;
        }

        let events = self.active_event_log_mut().redo();
        let applied = !events.is_empty();

        // Apply all events collected during redo
        for event in events {
            self.apply_event_to_active_buffer(&event);
        }

        // Update modified status based on event log position
        self.active_window_mut().update_modified_from_event_log();
        if applied {
            self.clear_edit_report();
        }
    }
}
