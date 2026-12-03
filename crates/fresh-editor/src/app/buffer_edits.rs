//! Edits to any buffer of the active window that did not come from typing
//! in it: a plugin's (`InsertText` / `DeleteRange`), or another client's
//! edit to a shared document (`app/shared_docs.rs`). Each carries along
//! what typing carries — every split's cursors, search overlays, plugin
//! markers, the language server — and is recorded for undo only when asked.

use crate::model::cursor::Cursors;
use crate::model::event::{BufferId, CursorId, EditText, Event};

use super::Editor;

impl Editor {
    /// Insert `text` at `position` in buffer `buffer_id` of the active
    /// window, with everything an edit carries along (every split's cursors,
    /// search overlays, plugin markers, the language server), recorded for
    /// undo when `record_undo` — not when someone else made it (another
    /// client of a shared document).
    pub(crate) fn insert_text_in_buffer(
        &mut self,
        buffer_id: BufferId,
        position: usize,
        text: impl Into<EditText>,
        record_undo: bool,
    ) {
        let text: EditText = text.into();
        let text_len = text.len();
        let event = Event::Insert {
            position,
            text,
            cursor_id: CursorId(0),
        };
        // Deriving the change reads the line up to the edit to convert byte
        // offsets into UTF-16 positions; on a one-long-line file that is
        // megabytes per edit, and it is wasted when the buffer has no server
        // to receive it.
        let lsp_changes = if self.active_window().lsp_change_could_be_sent(buffer_id) {
            self.active_window()
                .collect_lsp_changes_for_buffer(buffer_id, &event)
        } else {
            Vec::new()
        };
        let edited = if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .expect("active window present")
            .buffer_state_mut(buffer_id)
        {
            // Apply to buffer with dummy cursors (real cursors adjusted below)
            state.apply(&mut Cursors::default(), &event);
            if record_undo {
                if let Some(log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
                    log.append(event);
                }
            }
            true
        } else {
            false
        };
        // Adjust cursors in all splits that display this buffer
        for leaf_id in self
            .active_window()
            .split_manager()
            .splits_for_buffer(buffer_id)
        {
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&leaf_id)
            {
                view_state
                    .buffer_tab_state_mut()
                    .cursors
                    .adjust_for_edit(position, 0, text_len);
            }
        }
        // Keep search-match highlights consistent with the edit (issue #2414).
        self.reevaluate_plugin_edit_search_overlays(buffer_id, position, text_len);
        // Plugin edits bypass apply_event_to_active_buffer, so the plugin
        // interval markers must be shifted here too — otherwise plugin-tracked
        // decorations (e.g. markdown table borders) keep stale coordinates.
        #[cfg(feature = "plugins")]
        self.shift_plugin_markers_for_edit(buffer_id, position, 0, text_len);
        if edited {
            self.active_window_mut()
                .send_lsp_changes_for_buffer(buffer_id, lsp_changes);
        }
    }

    /// Delete `range` in buffer `buffer_id` of the active window; see
    /// [`Self::insert_text_in_buffer`].
    pub(crate) fn delete_range_in_buffer(
        &mut self,
        buffer_id: BufferId,
        range: std::ops::Range<usize>,
        record_undo: bool,
    ) {
        let delete_start = range.start;
        let delete_len = range.end.saturating_sub(range.start);
        let deleted_text = self
            .windows
            .get_mut(&self.active_window)
            .expect("active window present")
            .buffer_state_mut(buffer_id)
            .map(|state| state.get_edit_text(range.start, range.end))
            .unwrap_or_default();
        let removed_newline = deleted_text.contains('\n');
        let event = Event::Delete {
            range,
            deleted_text,
            cursor_id: CursorId(0),
        };
        // Gated as in `handle_insert_text`.
        let lsp_changes = if self.active_window().lsp_change_could_be_sent(buffer_id) {
            self.active_window()
                .collect_lsp_changes_for_buffer(buffer_id, &event)
        } else {
            Vec::new()
        };
        let edited = if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .expect("active window present")
            .buffer_state_mut(buffer_id)
        {
            // Apply to buffer with dummy cursors (real cursors adjusted below)
            state.apply(&mut Cursors::default(), &event);
            if record_undo {
                if let Some(log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
                    log.append(event);
                }
            }
            true
        } else {
            false
        };
        // Adjust cursors in all splits that display this buffer
        for leaf_id in self
            .active_window()
            .split_manager()
            .splits_for_buffer(buffer_id)
        {
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&leaf_id)
            {
                view_state.buffer_tab_state_mut().cursors.adjust_for_edit(
                    delete_start,
                    delete_len,
                    0,
                );
            }
        }
        // Keep search-match highlights consistent with the edit (issue #2414).
        self.reevaluate_plugin_edit_search_overlays(buffer_id, delete_start, 0);
        // Plugin edits bypass apply_event_to_active_buffer; shift plugin interval
        // markers here too so plugin-tracked decorations ride the deletion, and
        // bring the plugin line-offer set across it for the same reason.
        #[cfg(feature = "plugins")]
        self.shift_plugin_markers_for_edit(buffer_id, delete_start, delete_len, 0);
        if edited {
            self.active_window_mut()
                .send_lsp_changes_for_buffer(buffer_id, lsp_changes);
        }
        if removed_newline {
            self.handle_refresh_lines(buffer_id);
        } else {
            self.adjust_seen_byte_ranges_for_edit(buffer_id, delete_start, delete_len, 0);
        }
    }

    /// Re-evaluate the active window's search-match overlays around a region a
    /// plugin just edited.
    ///
    /// Plugin text edits (`InsertText` / `DeleteRange`) apply straight to the
    /// buffer state and bypass `apply_event_to_active_buffer`, so they miss the
    /// search-overlay reevaluation that normal edits get. Without this, a delete
    /// that erased a highlighted match would leave the match's overlay clamped to
    /// the deletion point; a following insert then pushes that collapsed overlay
    /// forward, producing a phantom match position that "find next" jumps to
    /// (issue #2414). Re-scanning the edited line(s) clears the stale overlay and
    /// re-anchors highlights to the text that actually matches.
    ///
    /// Scoped to the active buffer: search overlays for the current search live
    /// in the active buffer's state, so editing a background buffer has no search
    /// highlights to refresh.
    pub(crate) fn reevaluate_plugin_edit_search_overlays(
        &mut self,
        buffer_id: BufferId,
        edit_start: usize,
        edit_new_len: usize,
    ) {
        if buffer_id != self.active_buffer() {
            return;
        }
        if self.active_window().interactive_replace_state.is_some() {
            // Interactive replace manages its own highlight lifecycle.
            return;
        }
        let (search_fg, search_bg) = {
            let theme = self.theme.read().unwrap();
            (theme.search_match_fg, theme.search_match_bg)
        };
        self.active_window_mut().reevaluate_search_overlays_around(
            edit_start,
            edit_new_len,
            search_fg,
            search_bg,
        );
    }
}
