//! Text-manipulation orchestrators on `Editor`.
//!
//! Smart-home, comment toggling, bracket matching — operations that read
//! cursor + buffer state, compute a target position or edit, and apply
//! events to the active buffer. Pure decision logic for smart-home lives
//! in `super::smart_home`; these methods are the cross-cutting drivers.

use crate::config::{CommentStyle, LanguageConfig};
use crate::model::cursor::GoalColumn;
use fresh_i18n::t;

use crate::model::event::{Event, LeafId};

use super::Editor;

/// The start of the line after the one at `line_start`: one past its line
/// break, or the buffer's end when it has none.
///
/// Reads the buffer's own bytes rather than asking the line iterator.
/// `next_line` caps each piece it yields at `MAX_LINE_BYTES`, which its own
/// docs call a read budget rather than document structure, and hands back a
/// lossily decoded `String` whose length runs ahead of the line's on
/// invalid UTF-8 — neither of which may decide where a line ends.
fn next_line_start_after(
    state: &mut crate::state::EditorState,
    line_start: usize,
    buffer_len: usize,
) -> usize {
    /// Enough for an ordinary line in one read, and a bounded number of
    /// reads for a minified one.
    const STEP: usize = 4096;
    let mut at = line_start;
    while at < buffer_len {
        let chunk = state.buffer.slice_bytes(at..buffer_len.min(at + STEP));
        if chunk.is_empty() {
            break;
        }
        if let Some(found) = chunk.iter().position(|&byte| byte == b'\n') {
            return at + found + 1;
        }
        at += chunk.len();
    }
    buffer_len
}

/// Where a line's own text ends: `next` taken back over a line break if
/// there is one, never past `line_start`.
fn strip_line_break(
    state: &mut crate::state::EditorState,
    line_start: usize,
    next: usize,
) -> usize {
    let mut end = next.max(line_start);
    for byte in [b'\n', b'\r'] {
        if end > line_start && state.buffer.slice_bytes(end - 1..end).first() == Some(&byte) {
            end -= 1;
        }
    }
    end
}

impl Editor {
    /// Smart home: toggle between line start and first non-whitespace character.
    ///
    /// Runs independently for every cursor so multi-cursor selections all move
    /// to their respective line starts / first-non-ws positions. With `select`
    /// the selection is extended to the same target instead
    /// (`select_smart_home`).
    pub(super) fn smart_home(&mut self, select: bool) {
        self.home_to_indentation(select, true);
    }

    /// Back to indentation (Emacs `M-m`): move every cursor to the first
    /// non-whitespace character of its physical line. Unlike smart home it
    /// never toggles, so pressing it again leaves the cursor where it is.
    pub(super) fn move_to_indentation(&mut self) {
        self.home_to_indentation(false, false);
    }

    /// Shared driver for [`Self::smart_home`] and
    /// [`Self::move_to_indentation`]. With `toggle` a cursor already on the
    /// first non-whitespace character goes to the line start, and soft-wrapped
    /// lines are handled per visual row; without it the target is always the
    /// physical line's indentation.
    fn home_to_indentation(&mut self, select: bool, toggle: bool) {
        let estimated_line_length = self.config.editor.estimated_line_length;
        let line_wrap = self.config.editor.line_wrap;

        // Snapshot every cursor up front; the move events we emit below
        // mutate the cursor table while we iterate.
        let cursors: Vec<(crate::model::event::CursorId, crate::model::cursor::Cursor)> = self
            .active_cursors()
            .iter()
            .map(|(id, c)| (id, *c))
            .collect();

        let split_id = if line_wrap && toggle {
            Some(self.active_window().split_manager().active_split())
        } else {
            None
        };

        let mut events: Vec<Event> = Vec::new();

        for (cursor_id, cursor) in cursors {
            // Try the visual-line path first when line wrap is on.
            let visual_target = if let Some(split_id) = split_id {
                self.smart_home_visual_line(
                    split_id,
                    cursor.position,
                    cursor.sticky_column,
                    estimated_line_length,
                )
            } else {
                None
            };

            let new_pos = if let Some(pos) = visual_target {
                pos
            } else {
                // Fall back to physical-line toggle.
                let state = self.active_state_mut();
                // The line's real start. Asking the reader for it scans back on
                // a budget and, when the budget runs out, reports how far it
                // looked — a "line start" in the middle of the line. Home then
                // lands there, and a second press is needed to reach the real
                // one, which is exactly what a long line used to do.
                let buffer_len = state.buffer.len();
                let line_start = state
                    .buffer
                    .prev_line_start_within(cursor.position, buffer_len)
                    .unwrap_or(0);
                // Only the indent decides where Home goes, and indentation is at
                // the front of the line — so read a page of it rather than the
                // line, which on a minified file is the file.
                const INDENT_SCAN_BYTES: usize = 4096;
                let head_len = INDENT_SCAN_BYTES.min(buffer_len.saturating_sub(line_start));
                let head = state
                    .buffer
                    .get_text_range_mut(line_start, head_len)
                    .unwrap_or_default();
                let head = String::from_utf8_lossy(&head);
                if toggle {
                    // The line is its own one row: the browser's Home asks
                    // the same question of its rows.
                    match super::smart_home::smart_home_on_row(
                        &head,
                        usize::MAX,
                        true,
                        cursor.position - line_start,
                    ) {
                        super::smart_home::SmartHomeTarget::At(offset) => line_start + offset,
                        // Only a later row of a wrapped line answers this.
                        super::smart_home::SmartHomeTarget::PreviousVisualRowStart => line_start,
                    }
                } else {
                    super::smart_home::first_non_whitespace_offset(&head, usize::MAX)
                        .map_or(line_start, |offset| line_start + offset)
                }
            };

            // Selecting extends from the existing anchor, or starts one where
            // the cursor was. Otherwise respect Emacs-style mark mode: preserve
            // the anchor when movement should keep extending the selection
            // (e.g. after Set Mark), so the Home key extends the selection
            // instead of collapsing it.
            let new_anchor = if select {
                Some(cursor.anchor.unwrap_or(cursor.position))
            } else if cursor.deselect_on_move {
                None
            } else {
                cursor.anchor
            };

            events.push(Event::MoveCursor {
                cursor_id,
                old_position: cursor.position,
                new_position: new_pos,
                old_anchor: cursor.anchor,
                new_anchor,
                old_sticky_column: cursor.sticky_column,
                new_sticky_column: None,
            });
        }

        if events.is_empty() {
            return;
        }

        let batch = if events.len() == 1 {
            events.into_iter().next().unwrap()
        } else {
            Event::Batch {
                events,
                description: "Smart home (multi-cursor)".to_string(),
            }
        };
        self.active_event_log_mut().append(batch.clone());
        self.apply_event_to_active_buffer(&batch);
    }

    /// Compute the smart-home target for a visual (soft-wrapped) line.
    ///
    /// Adapter around [`super::smart_home::smart_home_on_row`]: fetches the
    /// visual row's start, length and text, then
    /// delegates the decision. When the pure helper returns
    /// [`SmartHomeTarget::PreviousVisualRowStart`] the caller issues the
    /// extra layout lookup here.
    fn smart_home_visual_line(
        &mut self,
        split_id: LeafId,
        cursor_pos: usize,
        goal_col: Option<GoalColumn>,
        estimated_line_length: usize,
    ) -> Option<usize> {
        use super::smart_home::{smart_home_on_row, SmartHomeTarget};

        // With the cursor's goal column, so a caret drawn on the end of a row
        // a wrap broke inside a run gets that row's start and not the start of
        // the row below, which draws the byte.
        let visual_start = self
            .active_window()
            .visual_line_start(split_id, cursor_pos, goal_col, false)?;

        // Determine the physical line start to tell first-row from continuation.
        // The buffer the user is on, which `split_id`'s pane shows — not
        // the split manager's active leaf, whose buffer tab is behind the
        // group while a group is shown.
        let buffer_id = self.active_buffer();
        let state = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&buffer_id)?;
        let mut iter = state
            .buffer
            .line_iterator(visual_start, estimated_line_length);
        let (phys_line_start, content) = iter.next_line()?;

        let is_first_visual_row = visual_start == phys_line_start;

        // The row's length only matters on the first visual row (its
        // indentation is looked for on it).
        let visual_len = if is_first_visual_row {
            let visual_end = self
                .active_window()
                .visual_line_end(split_id, cursor_pos, goal_col, false)
                .map(|(end, _col)| end)
                .unwrap_or(visual_start);
            visual_end.saturating_sub(visual_start)
        } else {
            0
        };

        match smart_home_on_row(
            &content,
            visual_len,
            is_first_visual_row,
            cursor_pos.saturating_sub(visual_start),
        ) {
            SmartHomeTarget::At(offset) => Some(visual_start + offset),
            SmartHomeTarget::PreviousVisualRowStart => self
                .active_window()
                .visual_line_start(split_id, cursor_pos, goal_col, true),
        }
    }

    /// Toggle comment on the current line or selection
    pub(super) fn toggle_comment(&mut self) {
        // The language's line comment, or the pair it has instead (CSS,
        // HTML); nothing to do when it has neither.
        let language = &self.active_state().language;
        let Some(style) = self
            .config
            .languages
            .get(language)
            .and_then(LanguageConfig::comment_style)
        else {
            return;
        };

        let estimated_line_length = self.config.editor.estimated_line_length;

        let cursor = *self.active_cursors().primary();
        let cursor_id = self.active_cursors().primary_id();
        let state = self.active_state_mut();

        // Save original selection info to restore after edit
        let original_anchor = cursor.anchor;
        let original_position = cursor.position;
        let had_selection = original_anchor.is_some();

        let (start_pos, end_pos) = if let Some(range) = cursor.selection_range() {
            (range.start, range.end)
        } else {
            let iter = state
                .buffer
                .line_iterator(cursor.position, estimated_line_length);
            let line_start = iter.current_position();
            (line_start, cursor.position)
        };

        // Find all line starts in the range
        let buffer_len = state.buffer.len();
        let mut line_starts = Vec::new();
        let mut iter = state.buffer.line_iterator(start_pos, estimated_line_length);
        let mut current_pos = iter.current_position();
        line_starts.push(current_pos);

        while let Some((_, content)) = iter.next_line() {
            current_pos += content.len();
            if current_pos >= end_pos || current_pos >= buffer_len {
                break;
            }
            let next_iter = state
                .buffer
                .line_iterator(current_pos, estimated_line_length);
            let next_start = next_iter.current_position();
            if next_start != *line_starts.last().unwrap() {
                line_starts.push(next_start);
            }
            iter = state
                .buffer
                .line_iterator(current_pos, estimated_line_length);
        }

        // Comment them, or uncomment them when all are, from the start of
        // each line. The decision is fresh-core `line_edit`'s; the web
        // client runs its line-comment half through the wasm bridge, and
        // the block half not yet (#4061).
        const HEAD: usize = fresh_core::line_edit::COMMENT_HEAD;
        let heads: Vec<Vec<u8>> = line_starts
            .iter()
            .map(|&line_start| {
                state
                    .buffer
                    .slice_bytes(line_start..buffer_len.min(line_start + HEAD))
            })
            .collect();
        let toggle = match &style {
            CommentStyle::Line(prefix) => {
                let head_refs: Vec<&[u8]> = heads.iter().map(Vec::as_slice).collect();
                let prefix = fresh_core::line_edit::comment_prefix(prefix);
                fresh_core::line_edit::toggle_comment(&prefix, &head_refs)
            }
            CommentStyle::Block { start, end } => {
                // Where each line's content ends, which is where the
                // closing marker goes.
                //
                // Not from what the line iterator yielded: `next_line` caps
                // each piece at `MAX_LINE_BYTES` and its own docs call that
                // a read budget rather than document structure, so a
                // minified stylesheet — one line of a few hundred KB — would
                // put the closing marker 100 KB in, splitting a declaration
                // in two. It is also a lossily decoded `String`, whose
                // length runs ahead of the line's on invalid UTF-8. The
                // next line's start, and the buffer's end for the last
                // line, are neither capped nor decoded.
                let content_ends: Vec<usize> = line_starts
                    .iter()
                    .enumerate()
                    .map(|(line, &line_start)| {
                        let next = line_starts.get(line + 1).copied().unwrap_or_else(|| {
                            next_line_start_after(state, line_start, buffer_len)
                        });
                        strip_line_break(state, line_start, next)
                    })
                    .collect();
                // Each line's own last bytes, for reading a closing marker
                // back off it.
                let tails: Vec<Vec<u8>> = line_starts
                    .iter()
                    .zip(&content_ends)
                    .map(|(&line_start, &content_end)| {
                        state.buffer.slice_bytes(
                            content_end.saturating_sub(HEAD).max(line_start)..content_end,
                        )
                    })
                    .collect();
                let block: Vec<fresh_core::line_edit::BlockLine> = heads
                    .iter()
                    .zip(&tails)
                    .zip(&line_starts)
                    .zip(&content_ends)
                    .map(|(((head, tail), &line_start), &content_end)| {
                        fresh_core::line_edit::BlockLine::new(head, tail, content_end - line_start)
                    })
                    .collect();
                fresh_core::line_edit::toggle_block_comment(start, end, &block)
            }
        };
        let all_commented = toggle.uncomment;

        let mut events = Vec::new();
        // Track (edit_position, byte_delta) for calculating new cursor positions
        // delta is positive for insertions, negative for deletions
        let mut position_deltas: Vec<(usize, isize)> = Vec::new();

        // Each line's patch, the last line's first.
        for patch in toggle.patches.iter().rev() {
            let at = line_starts[patch.line] + patch.at;
            if patch.delete > 0 {
                let deleted_text =
                    String::from_utf8_lossy(&state.buffer.slice_bytes(at..at + patch.delete))
                        .to_string();
                events.push(Event::Delete {
                    range: at..at + patch.delete,
                    deleted_text: deleted_text.into(),
                    cursor_id,
                });
                // Keyed on the offset the edit is really made at, which
                // the block path needs twice over: a line takes two
                // patches there (the opening marker after its indentation,
                // the closing one at its end), and crediting both to the
                // line start would shift any endpoint past that start by
                // the closing marker too.
                position_deltas.push((at, -(patch.delete as isize)));
            }
            if !patch.insert.is_empty() {
                events.push(Event::Insert {
                    position: at,
                    text: patch.insert.clone().into(),
                    cursor_id,
                });
                position_deltas.push((at, patch.insert.len() as isize));
            }
        }

        if events.is_empty() {
            return;
        }

        let action_desc = if all_commented {
            "Uncomment"
        } else {
            "Comment"
        };

        // If there was a selection, add a MoveCursor event to restore it
        if had_selection {
            // Cumulative shift for a position from the edits before it. The
            // selection's end moves with a comment prefix inserted right at
            // it, so the prefix is inside the selection, as at its start.
            let calc_shift = |original_pos: usize| -> isize {
                let mut shift: isize = 0;
                for &(edit_pos, delta) in &position_deltas {
                    if edit_pos < original_pos {
                        // A position inside a removed prefix goes to where
                        // the prefix was, not past it.
                        shift += delta.max(edit_pos as isize - original_pos as isize);
                    } else if edit_pos == original_pos && original_pos == end_pos {
                        shift += delta.max(0);
                    }
                }
                shift
            };

            let anchor_shift = calc_shift(original_anchor.unwrap_or(0));
            let position_shift = calc_shift(original_position);

            let new_anchor = (original_anchor.unwrap_or(0) as isize + anchor_shift).max(0) as usize;
            let new_position = (original_position as isize + position_shift).max(0) as usize;

            events.push(Event::MoveCursor {
                cursor_id,
                old_position: original_position,
                new_position,
                old_anchor: original_anchor,
                new_anchor: Some(new_anchor),
                old_sticky_column: None,
                new_sticky_column: None,
            });
        }

        // Use optimized bulk edit for multi-line comment toggle
        let description = format!("{} lines", action_desc);
        if let Some(applied) = self.apply_events_as_bulk_edit(events, description) {
            self.active_event_log_mut().append(applied);
        }

        self.set_status_message(
            t!(
                "lines.action",
                action = action_desc,
                count = line_starts.len()
            )
            .to_string(),
        );
    }

    /// Go to matching bracket
    pub(super) fn goto_matching_bracket(&mut self) {
        let cursor = *self.active_cursors().primary();
        let cursor_id = self.active_cursors().primary_id();
        let state = self.active_state_mut();

        let pos = cursor.position;
        if pos >= state.buffer.len() {
            self.set_status_message(t!("diagnostics.bracket_none").to_string());
            return;
        }

        let bytes = state.buffer.slice_bytes(pos..pos + 1);
        if bytes.is_empty() {
            self.set_status_message(t!("diagnostics.bracket_none").to_string());
            return;
        }

        let ch = bytes[0] as char;

        // The same pair table the highlighter uses, and the same language
        // question: `<` and `>` are brackets only where they are delimiters
        // rather than comparison operators (issue #3090). Asking it here too
        // is what keeps the jump and the colouring telling one story — with a
        // table of its own, this command still walked into the `<` of
        // `if (a < b)` and called it the enclosing bracket.
        let angle_brackets = state
            .highlighter
            .language()
            .is_some_and(|language| language.angle_brackets_are_delimiters());
        let bracket_pairs = crate::view::bracket_highlight_overlay::bracket_pairs(angle_brackets);
        let bracket_info =
            crate::view::bracket_highlight_overlay::get_bracket_pair(ch, angle_brackets);

        // On a bracket, its match; elsewhere, the match of the bracket
        // enclosing the cursor. Found with the highlight's scan, though
        // without its comment and string ranges, which only a drawn frame
        // has.
        use crate::view::bracket_highlight_overlay::{
            find_enclosing_bracket, find_matching_bracket,
        };
        let (opening, closing, start, forward) = match bracket_info {
            Some((opening, closing, forward)) => (opening, closing, pos, forward),
            None => match find_enclosing_bracket(&state.buffer, pos, bracket_pairs, &[]) {
                Some((opening, closing, at)) => (opening, closing, at, true),
                None => {
                    self.set_status_message(t!("diagnostics.bracket_none").to_string());
                    return;
                }
            },
        };
        let bound = if forward { usize::MAX } else { 0 };
        let matching_pos =
            find_matching_bracket(&state.buffer, start, opening, closing, forward, &[], bound);

        if let Some(new_pos) = matching_pos {
            // Respect Emacs-style mark mode: when movement should preserve the
            // selection (e.g. after Set Mark), keep the anchor so jumping to the
            // matching bracket extends the selection instead of collapsing it.
            let new_anchor = if cursor.deselect_on_move {
                None
            } else {
                cursor.anchor
            };
            let event = Event::MoveCursor {
                cursor_id,
                old_position: cursor.position,
                new_position: new_pos,
                old_anchor: cursor.anchor,
                new_anchor,
                old_sticky_column: cursor.sticky_column,
                new_sticky_column: None,
            };
            self.active_event_log_mut().append(event.clone());
            self.apply_event_to_active_buffer(&event);
        } else {
            self.set_status_message(t!("diagnostics.bracket_no_match").to_string());
        }
    }
}

#[cfg(test)]
mod tests {
    //! Where a line ends, for the block comment's closing marker.
    //!
    //! `next_line` caps each piece it yields at `MAX_LINE_BYTES` and hands
    //! it back lossily decoded, and its own docs say that cap is a read
    //! budget rather than document structure. A minified stylesheet is one
    //! line of a few hundred KB, so reading the line's end off a piece puts
    //! the closing marker 100 KB in — inside a declaration.

    use super::{next_line_start_after, strip_line_break};
    use crate::config::LARGE_FILE_THRESHOLD_BYTES;
    use crate::model::cursor::Cursors;
    use crate::model::event::{CursorId, Event};
    use crate::state::EditorState;
    use fresh_editor_core::primitives::line_iterator::MAX_LINE_BYTES;
    use std::sync::Arc;

    fn state_of(text: &str) -> EditorState {
        let mut state = EditorState::new(
            80,
            24,
            LARGE_FILE_THRESHOLD_BYTES as usize,
            Arc::new(crate::model::filesystem::StdFileSystem),
        );
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.to_string().into(),
                cursor_id: CursorId::UNDO_SENTINEL,
            },
        );
        state
    }

    #[test]
    fn a_line_past_the_read_cap_still_ends_where_it_ends() {
        let long = "x".repeat(MAX_LINE_BYTES + 5_000);
        let text = format!("{long}\nshort\n");
        let mut state = state_of(&text);
        let buffer_len = state.buffer.len();

        let next = next_line_start_after(&mut state, 0, buffer_len);
        assert_eq!(next, long.len() + 1, "one past the line's own break");
        assert_eq!(
            strip_line_break(&mut state, 0, next),
            long.len(),
            "and the line's text ends before it, not at the {MAX_LINE_BYTES}-byte \
             read cap"
        );
    }

    #[test]
    fn the_last_line_of_a_buffer_ends_at_its_end() {
        let mut state = state_of("only\n");
        let buffer_len = state.buffer.len();
        let next = next_line_start_after(&mut state, 0, buffer_len);
        assert_eq!(next, 5, "one past the break it does have");
        assert_eq!(strip_line_break(&mut state, 0, next), 4);

        let mut state = state_of("no break");
        let buffer_len = state.buffer.len();
        let next = next_line_start_after(&mut state, 0, buffer_len);
        assert_eq!(next, buffer_len, "a line with no break ends at the buffer");
        assert_eq!(strip_line_break(&mut state, 0, next), buffer_len);
    }

    #[test]
    fn a_crlf_line_ends_before_both_of_its_bytes() {
        let mut state = state_of("a\r\nb\r\n");
        let buffer_len = state.buffer.len();
        let next = next_line_start_after(&mut state, 0, buffer_len);
        assert_eq!(next, 3, "one past the \\n");
        assert_eq!(
            strip_line_break(&mut state, 0, next),
            1,
            "and the text ends before the \\r as well"
        );
    }

    #[test]
    fn an_empty_line_cannot_be_taken_back_past_its_start() {
        let mut state = state_of("\n\n");
        assert_eq!(strip_line_break(&mut state, 1, 2), 1, "nothing to strip to");
        assert_eq!(strip_line_break(&mut state, 1, 1), 1);
    }
}
