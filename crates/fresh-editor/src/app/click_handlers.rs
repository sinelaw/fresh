//! Click and scroll-position helpers on `Editor`.
//!
//! - `calculate_max_scroll_position`: the small helper that caps a
//!   scroll-driven move so the last line lands at the bottom of the view.
//! - `fold_toggle_line_at_screen_position`: maps a click in the gutter to
//!   the byte to fold/unfold (uses the pure helper from
//!   `super::click_geometry`).
//! - `handle_editor_click`: dispatches mouse clicks to gutter / scrollbar
//!   / caret placement. A plain click places the caret and collapses to
//!   one cursor; Shift/Ctrl extend the selection. No click adds a cursor.
//!
//! (`handle_file_explorer_click` lives with its component in
//! `chrome/file_explorer.rs`.)

use anyhow::Result as AnyhowResult;

use crate::input::keybindings::Action;
use crate::model::cursor::GoalColumn;
use crate::model::event::BufferId;
use crate::services::plugins::hooks::HookArgs;

use super::Editor;

impl Editor {
    // `calculate_max_scroll_position` lives on `impl Window` — call it via
    // `Window::calculate_max_scroll_position(buffer, viewport_height)`.

    pub(super) fn fold_toggle_line_at_screen_position(
        &self,
        col: u16,
        row: u16,
    ) -> Option<(BufferId, usize)> {
        // Which pane covers the cell, and where its content is — one
        // question the shell answers from the tree, rather than a scan of
        // the painter's record repeating the containment test by hand.
        let (split_id, content_rect) = self.pane_content_at(col, row)?;
        let buffer_id = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.pane_buffer(split_id))?;
        let (split_id, buffer_id, content_rect) = (&split_id, &buffer_id, &content_rect);
        // Neither a terminal grid nor a composite view has fold gutters.
        if self.active_window().is_terminal_buffer(*buffer_id)
            || self.active_window().is_composite_buffer(*buffer_id)
        {
            return None;
        }

        let (gutter_width, collapsed_header_bytes) = {
            let state = self
                .windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(buffer_id)?;
            let headers = self
                .active_window()
                .split_view_states()
                .get(split_id)
                .map(|vs| {
                    vs.buffer_tab_state()
                        .folds
                        .collapsed_header_bytes(&state.buffer, &state.marker_list)
                })
                .unwrap_or_default();
            (self.pane_gutter_width(*split_id, *buffer_id), headers)
        };

        let cached_mappings = self
            .active_window()
            .pane_view(*split_id)
            .map(|v| v.rows.clone());
        let fallback = self
            .active_window()
            .split_view_states()
            .get(split_id)
            .map(|vs| vs.buffer_tab_state().viewport.top_byte())
            .unwrap_or(0);
        let compose_width = self
            .active_window()
            .split_view_states()
            .get(split_id)
            .and_then(|vs| vs.buffer_tab_state().compose_width);
        let view_mode = self
            .active_window()
            .split_view_states()
            .get(split_id)
            .map(|vs| vs.buffer_tab_state().view_mode.clone())
            .unwrap_or_default();

        let target_position = super::click_geometry::screen_to_buffer_position(
            col,
            row,
            *content_rect,
            gutter_width,
            cached_mappings.as_deref(),
            fallback,
            true,
            compose_width,
            &view_mode,
        )?;

        // The column within the row as laid out (gutter first), mirrored
        // back when a right-to-left UI draws the gutter on the right.
        let content_col = super::click_geometry::logical_content_col(
            col,
            *content_rect,
            gutter_width,
            compose_width,
            &view_mode,
        );
        let state = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(buffer_id)?;
        let fold_indicators_visible = self
            .active_window()
            .split_view_states()
            .get(split_id)
            .map(|vs| vs.buffer_tab_state().fold_indicators_visible())
            .unwrap_or(true);
        if let Some(byte_pos) = super::click_geometry::fold_toggle_byte_from_position(
            state,
            &collapsed_header_bytes,
            target_position,
            content_col,
            gutter_width,
            fold_indicators_visible,
        ) {
            return Some((*buffer_id, byte_pos));
        }

        None
    }

    /// The buffer row and byte column of a press on `buffer_id`'s pane, as
    /// the `mouse_click` hook reports them.
    ///
    /// **A described pane has no screen-to-line projection, and must say
    /// so rather than answer.** Its content is the panel's subtree, not the
    /// buffer's leaf, so no rows are settled for it and a byte would be a
    /// number that is wrong for every click but one; `None` is what the
    /// `mouse_click` hook's `Option` fields mean by "no position".
    fn click_buffer_row_col(
        &self,
        buffer_id: BufferId,
        byte: Option<usize>,
    ) -> (Option<u32>, Option<u32>) {
        if self.pane_panel_is_described(buffer_id) {
            return (None, None);
        }
        let Some(byte_pos) = byte else {
            return (None, None);
        };
        let Some(state) = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.get(&buffer_id))
        else {
            return (None, None);
        };
        let (line, col_b) = state.buffer.position_to_line_col(byte_pos);
        (
            Some(line.min(u32::MAX as usize) as u32),
            Some(col_b.min(u32::MAX as usize) as u32),
        )
    }

    /// Tell plugins listening on `mouse_click` about a press on a pane's
    /// content: which button, and every modifier held with it (#3932).
    #[allow(clippy::too_many_arguments)]
    fn run_mouse_click_hook(
        &self,
        button: &str,
        modifiers: crossterm::event::KeyModifiers,
        col: u16,
        row: u16,
        content_rect: ratatui::layout::Rect,
        buffer_id: BufferId,
        (buffer_row, buffer_col): (Option<u32>, Option<u32>),
    ) {
        let plugins = self.plugin_manager.read().unwrap();
        if !plugins.has_subscribers("mouse_click") {
            return;
        }
        plugins.run_hook(
            "mouse_click",
            HookArgs::MouseClick {
                column: col,
                row,
                button: button.to_string(),
                modifiers: mouse_click_modifiers(modifiers),
                content_x: content_rect.x,
                content_y: content_rect.y,
                buffer_id: Some(buffer_id.0 as u64),
                buffer_row,
                buffer_col,
            },
        );
    }

    /// A right press on text a language server marked — a misspelled word, an
    /// unused variable — opens the code actions for it, the menu
    /// `lsp_code_actions` opens at the caret. The caret goes to the pressed
    /// text first: the request, the menu's place and the edit it makes are
    /// all about where the caret is. A right press on anything else is left
    /// alone, caret and all.
    pub(crate) fn offer_fixes_at_press(
        &mut self,
        pane: crate::model::event::LeafId,
        byte: Option<usize>,
        col: u16,
        row: u16,
    ) -> AnyhowResult<()> {
        let (Some(byte), Some(buffer_id), Some(content_rect)) = (
            byte,
            self.active_window().pane_buffer(pane),
            self.pane_content_rect(pane),
        ) else {
            return Ok(());
        };
        if self.pane_panel_is_described(buffer_id)
            || self.active_window().is_composite_buffer(buffer_id)
            || !self.press_is_on_text(pane, buffer_id, content_rect, col, row)
            || !self.lsp_diagnostic_covers(buffer_id, byte)
        {
            return Ok(());
        }

        self.focus_split(pane, buffer_id);
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        self.place_caret_for_fixes(byte);
        self.request_code_actions()
    }

    /// Whether the cell is one of the rows' own characters: not the gutter,
    /// not the room past a line's end or below the last line, whose presses
    /// answer the nearest byte.
    fn press_is_on_text(
        &self,
        pane: crate::model::event::LeafId,
        buffer_id: BufferId,
        content_rect: ratatui::layout::Rect,
        col: u16,
        row: u16,
    ) -> bool {
        let gutter_width = self.pane_gutter_width(pane, buffer_id);
        let (compose_width, view_mode) = self
            .active_window()
            .split_view_states()
            .get(&pane)
            .map(|vs| {
                let tab = vs.buffer_tab_state();
                (tab.compose_width, tab.view_mode.clone())
            })
            .unwrap_or_default();
        let content_col = super::click_geometry::logical_content_col(
            col,
            content_rect,
            gutter_width,
            compose_width,
            &view_mode,
        );
        content_col >= gutter_width
            && self
                .active_window()
                .pane_view(pane)
                .and_then(|v| {
                    v.click_target(
                        col.saturating_sub(content_rect.x),
                        row.saturating_sub(content_rect.y),
                    )
                })
                .is_some_and(|t| t.col_overshoot == 0 && t.row_overshoot == 0)
    }

    /// Move the caret to `byte` as a plain click does: the other cursors go,
    /// the rows on screen stay. A selection the byte is in is kept, so the
    /// actions offered are those for the selection.
    fn place_caret_for_fixes(&mut self, byte: usize) {
        use crate::model::event::Event;
        let primary = *self.active_cursors().primary();
        if primary
            .selection_range()
            .is_some_and(|range| range.contains(&byte))
        {
            return;
        }
        let (cursor_id, mut events) = self.active_cursors().collapse_to_oldest();
        let cursor = self
            .active_cursors()
            .get(cursor_id)
            .copied()
            .unwrap_or(primary);
        let moved = Event::MoveCursor {
            cursor_id,
            old_position: cursor.position,
            new_position: byte,
            old_anchor: cursor.anchor,
            new_anchor: None,
            old_sticky_column: cursor.sticky_column,
            new_sticky_column: None,
        };
        let event = if events.is_empty() {
            moved.clone()
        } else {
            events.push(moved.clone());
            Event::Batch {
                events,
                description: "Click".to_string(),
            }
        };
        self.active_event_log_mut().append(event.clone());
        self.apply_event_to_active_buffer(&event);
        self.track_cursor_movement(&moved);
    }

    /// A right or middle press on a pane's content: the `mouse_click` hook
    /// hears it, as its documentation promises. What a right press on marked
    /// text does besides is [`Self::offer_fixes_at_press`].
    pub(crate) fn aux_press_pane_content(
        &self,
        pane: crate::model::event::LeafId,
        byte: Option<usize>,
        col: u16,
        row: u16,
        button: &str,
        modifiers: crossterm::event::KeyModifiers,
    ) {
        let (Some(buffer_id), Some(content_rect)) = (
            self.active_window().pane_buffer(pane),
            self.pane_content_rect(pane),
        ) else {
            return;
        };
        let position = self.click_buffer_row_col(buffer_id, byte);
        self.run_mouse_click_hook(
            button,
            modifiers,
            col,
            row,
            content_rect,
            buffer_id,
            position,
        );
    }

    /// Handle click in editor content area
    #[allow(clippy::too_many_arguments)]
    pub(super) fn handle_editor_click(
        &mut self,
        byte: Option<usize>,
        col: u16,
        row: u16,
        split_id: crate::model::event::LeafId,
        buffer_id: BufferId,
        content_rect: ratatui::layout::Rect,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        use crate::model::event::{CursorId, Event};
        use crossterm::event::KeyModifiers;

        let (mc_buffer_row, mc_buffer_col) = self.click_buffer_row_col(buffer_id, byte);

        // A press on a widget never reaches here: a mounted panel's widgets
        // are nodes in the tree, and a node answers its own press and stops
        // it (`view::shell::widgets`). What arrives is a press the panel's
        // nodes declined, and the buffer's own readers below get it.

        // A line that points somewhere (`editor.setLineTargets`) opens its
        // target on click. Checked before the plugin hook so a declarative
        // index behaves the same whether or not anything is listening — its
        // author is typically a script that has already exited.
        #[cfg(feature = "plugins")]
        if let Some(brow) = mc_buffer_row {
            if let Some(target) = self.line_target_at(buffer_id, brow as usize) {
                self.follow_line_target(target, split_id);
                return Ok(());
            }
        }

        // Dispatch MouseClick hook to plugins
        // Plugins can handle clicks on their virtual buffers
        self.run_mouse_click_hook(
            "left",
            modifiers,
            col,
            row,
            content_rect,
            buffer_id,
            (mc_buffer_row, mc_buffer_col),
        );

        // Fixed buffer-group panels (toolbars/headers/footers) aren't
        // interactive targets: focusing them would let arrow keys move an
        // invisible cursor and scroll the pinned content. Swallow the click
        // after the plugin hook has had a chance to observe it. Scrollable
        // group panels still accept the click (focus routes to them) even
        // when their cursor is hidden.
        //
        // A widget-panel buffer can also be non-scrollable (it owns its own
        // scroll window, e.g. Search & Replace), but it IS an interactive
        // target — its click must still route focus to the split so
        // keyboard nav works afterward.
        if self.active_window().is_non_scrollable_buffer(buffer_id) {
            if self.widget_registry.panels_for_buffer(buffer_id).is_empty() {
                return Ok(());
            }
            // Widget panel: take the focus, then stop. The panel owns every
            // row it draws, and its nodes already answered any click that
            // landed on a control. A click that missed one — a
            // `labeledSection` border, the padding under a short list — must
            // not fall through to cursor placement: the buffer's cursor is
            // hidden, but the viewport still follows it, so the click scrolls
            // the panel's own header and buttons out of view with no way to
            // scroll them back.
            self.focus_split(split_id, buffer_id);
            return Ok(());
        }

        // Focus this split (handles terminal mode exit, tab state, etc.)
        self.focus_split(split_id, buffer_id);

        // Handle composite buffer clicks specially
        if self.active_window().is_composite_buffer(buffer_id) {
            return self.handle_composite_click(col, row, split_id, buffer_id, content_rect);
        }

        // A bare press on a terminal parked in implicit (drag-initiated)
        // scrollback abandons the selection gesture: resume the live grid and
        // fall through to the live-grid branch below, which re-records the
        // press as a potential selection origin — so the pane keeps behaving
        // like the live grid it appears to be (click focuses, click-then-drag
        // starts a fresh selection). Shift/Ctrl-clicks extend the selection
        // instead (the gesture continues), and explicit scrollback visits are
        // never resumed by a click.
        if self.active_window().is_terminal_buffer(buffer_id)
            && self
                .active_window()
                .split_terminal_drag_scrollback(split_id, buffer_id)
            && !modifiers.contains(KeyModifiers::SHIFT)
            && !modifiers.contains(KeyModifiers::CONTROL)
        {
            self.enter_terminal_mode();
        }

        // Live terminal grid: the grid overlay covers a stale buffer view, so
        // positioning a cursor at the click would land in invisible text — and
        // a bare click must keep the terminal live (click-to-focus-and-type).
        // Record the click as a potential selection origin instead: if a drag
        // follows, `begin_terminal_grid_selection` drops this split into
        // read-only scrollback (whose view is pixel-identical to the grid,
        // see `sync_terminal_to_buffer`) and starts a real text selection
        // anchored here.
        if self.active_window().is_terminal_buffer(buffer_id)
            && !self
                .active_window()
                .split_terminal_scrollback(split_id, buffer_id)
        {
            // `terminal.mouse_drag_selects = false` keeps the live grid
            // inert under drags: the click still focuses (above), no
            // selection origin is recorded.
            if self.config.terminal.mouse_drag_selects {
                self.active_window_mut().mouse_state.drag =
                    Some(crate::app::types::PointerDrag::TerminalPress {
                        pane: split_id,
                        buffer: buffer_id,
                        col,
                        row,
                    });
            }
            return Ok(());
        }

        // Ensure key context is Normal for non-terminal buffers
        // This handles the edge case where split/buffer don't change but we clicked from FileExplorer
        if !self.active_window().is_terminal_buffer(buffer_id) {
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;
        }

        // The rows the pane's last text pass drew, as its leaf keeps them —
        // the same rows the leaf answered `byte` from.
        let cached_mappings = self
            .active_window()
            .pane_view(split_id)
            .map(|v| v.rows.clone());

        // Get compose width for this split (adjusts content rect for centered layout)
        let compose_width = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .and_then(|vs| vs.buffer_tab_state().compose_width);
        let view_mode = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_state().view_mode.clone())
            .unwrap_or_default();

        // Shift-click extends the selection; Ctrl-click too, since some
        // terminals intercept Shift+click.
        let extend_selection =
            modifiers.contains(KeyModifiers::SHIFT) || modifiers.contains(KeyModifiers::CONTROL);
        let add_cursor = self.alt_click_adds_cursor(modifiers, buffer_id);

        let pane_gutter_width = self.pane_gutter_width(split_id, buffer_id);

        // Calculate clicked position in buffer
        let (toggle_fold_byte, onclick_action, click_target, cursor_snapshot) = if let Some(state) =
            self.windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .get(&buffer_id)
        {
            let gutter_width = pane_gutter_width;

            // **The byte is the leaf's; the overshoot is read from the same
            // rows.** The press carries the byte the pane's leaf answered
            // (`Event::text_byte`); how far past the drawn content the cell
            // was — what virtual space places the caret by — is the same
            // projection asked once more here, in the leaf's own cells
            // (`content_rect` is the tree's, as the leaf's rectangle was
            // when it answered), and the two agree because they are one
            // function over one view.
            let Some(click_target) = self.active_window().pane_view(split_id).and_then(|v| {
                v.click_target(
                    col.saturating_sub(content_rect.x),
                    row.saturating_sub(content_rect.y),
                )
            }) else {
                return Ok(());
            };
            if byte.is_some() {
                debug_assert_eq!(
                    byte,
                    Some(click_target.position),
                    "the press's byte is the leaf's answer for its cell"
                );
            }
            let target_position = byte.unwrap_or(click_target.position);

            // Toggle fold on gutter click if this line is foldable/collapsed
            // (Gutter first, as laid out: mirrored back in a right-to-left UI.)
            let content_col = super::click_geometry::logical_content_col(
                col,
                content_rect,
                gutter_width,
                compose_width,
                &view_mode,
            );
            let collapsed_header_bytes = self
                .active_window()
                .split_view_states()
                .get(&split_id)
                .map(|vs| {
                    vs.buffer_tab_state()
                        .folds
                        .collapsed_header_bytes(&state.buffer, &state.marker_list)
                })
                .unwrap_or_default();
            let fold_indicators_visible = self
                .active_window()
                .split_view_states()
                .get(&split_id)
                .map(|vs| vs.buffer_tab_state().fold_indicators_visible())
                .unwrap_or(true);
            let toggle_fold_byte = super::click_geometry::fold_toggle_byte_from_position(
                state,
                &collapsed_header_bytes,
                target_position,
                content_col,
                gutter_width,
                fold_indicators_visible,
            );

            let cursor_snapshot = self
                .active_window()
                .split_view_states()
                .get(&split_id)
                .map(|vs| {
                    // A plain click ends multi-cursor editing: every other
                    // cursor goes and the one kept moves to the click — as
                    // in VS Code, Sublime and Zed. Before this the click
                    // moved the primary and kept the rest, which may be
                    // out of the viewport, and the next keystroke edited
                    // every one of them (#3125). Shift/Ctrl-click extends
                    // the primary's selection and leaves the set alone.
                    //
                    // The collapse is `Esc`'s (`Cursors::collapse_to_oldest`):
                    // the survivor is the lowest id, not the primary.
                    let cursors = &vs.buffer_tab_state().cursors;
                    let (kept_id, removed) = if extend_selection || add_cursor {
                        (cursors.primary_id(), Vec::new())
                    } else {
                        cursors.collapse_to_oldest()
                    };
                    let cursor = cursors.get(kept_id).copied().unwrap_or(*cursors.primary());
                    (
                        kept_id,
                        cursor.position,
                        cursor.anchor,
                        cursor.sticky_column,
                        cursor.deselect_on_move,
                        removed,
                    )
                })
                .unwrap_or((CursorId(0), 0, None, None, true, Vec::new()));

            // Check for onClick text property at this position
            // This enables clickable UI elements in virtual buffers
            let onclick_action = state
                .text_properties
                .get_at(target_position)
                .iter()
                .find_map(|prop| {
                    prop.get("onClick")
                        .and_then(|v| v.as_str())
                        .map(|s| s.to_string())
                });

            (
                toggle_fold_byte,
                onclick_action,
                click_target,
                cursor_snapshot,
            )
        } else {
            return Ok(());
        };
        let mut target_position = click_target.position;
        let click_overshoot = click_target.col_overshoot;

        // Vertical virtual space: a click on the rows below the last line
        // (with the buffer's end on screen — the last cached row must be the
        // buffer's last display line) parks the cursor on a virtual line at
        // the clicked column, regardless of the last line's width. Only when
        // virtual space is fully on and the click doesn't extend a selection.
        let virtual_lines_below = self
            .buffers()
            .get(&buffer_id)
            .filter(|state| {
                click_target.row_overshoot > 0
                    && !extend_selection
                    && state.buffer_settings.virtual_space.cursor_beyond_eol()
                    && cached_mappings
                        .as_ref()
                        .and_then(|m| m.last())
                        .is_some_and(|m| m.line_end_byte == state.buffer.len())
            })
            .map(|_| click_target.row_overshoot)
            .unwrap_or(0);
        if virtual_lines_below > 0 {
            // The virtual line hangs off the end of the buffer; the byte
            // position resolved against the last real row (possibly
            // mid-line) doesn't apply.
            target_position = self
                .buffers()
                .get(&buffer_id)
                .map(|state| state.buffer.len())
                .unwrap_or(target_position);
        }

        if toggle_fold_byte.is_some() {
            self.active_window_mut()
                .toggle_fold_at_byte(buffer_id, target_position);
            return Ok(());
        }

        let (
            kept_cursor_id,
            old_position,
            old_anchor,
            old_sticky_column,
            deselect_on_move,
            removed_cursors,
        ) = cursor_snapshot;

        if let Some(action_name) = onclick_action {
            // Execute the action associated with this clickable element
            tracing::debug!(
                "onClick triggered at position {}: action={}",
                target_position,
                action_name
            );
            let empty_args = std::collections::HashMap::new();
            if let Some(action) = Action::from_str(&action_name, &empty_args) {
                return self.handle_action(action);
            }
            return Ok(());
        }

        // The goal column for later vertical movement is a *visual* column
        // (wide-char aware), not the byte column `offset_to_position` returns.
        // With virtual space on, a click past the end of a line keeps the
        // clicked column: the byte position clips to the content end and the
        // sticky column carries the overshoot. On a virtual line below the
        // buffer end the line is empty, so the clicked column is measured
        // from the line start (viewport column + horizontal scroll).
        let left_col = self
            .active_window()
            .split_view_states()
            .get(&split_id)
            .map(|vs| vs.buffer_tab_state().viewport.left_column)
            .unwrap_or(0);
        // The clicked byte's column as its row draws it — tabs out to the
        // buffer's tab stops, and on a soft-wrapped row counted from the
        // row's start — which is the column Up and Down measure their goal
        // in. A count of the line's characters gives tabs no width and
        // ignores wrapping, so the next Down landed columns to the left
        // (or, on a continuation row, at the next row's end).
        let drawn_column = self
            .active_window()
            .byte_to_visual_column(split_id, target_position);
        // Whether the clicked column puts the caret at the end of a row whose
        // end byte the row below draws (see the goal column below).
        let clicked_column_claims_row_end = self
            .active_window()
            .current_pane_view(split_id)
            .is_some_and(|view| {
                view.rows.iter().any(|row| {
                    row.claims_contested_end(
                        target_position,
                        Some(GoalColumn::walked(left_col + click_target.text_col)),
                    )
                })
            });
        let new_sticky_column = self.buffers().get(&buffer_id).and_then(|state| {
            if virtual_lines_below > 0 {
                return Some(GoalColumn::walked(left_col + click_target.text_col));
            }
            if click_overshoot > 0
                && !extend_selection
                && state.buffer_settings.virtual_space.cursor_beyond_eol()
            {
                if let Some(width) = crate::model::virtual_space::line_width_at_content_end(
                    &state.buffer,
                    target_position,
                ) {
                    return Some(GoalColumn::walked(width + click_overshoot));
                }
            }
            // A click past the content of a row a soft wrap broke inside a run
            // lands on that row's end — a byte the row below draws as its
            // first character. The clicked column is what keeps the caret on
            // the row clicked: at or past the row's content end, it is the
            // same goal column `End` leaves (`ViewLineMapping::contested_end`).
            // `drawn_column` cannot say it: the byte's cell is the row below's,
            // so it reads as that row's first column.
            if clicked_column_claims_row_end {
                return Some(GoalColumn::walked(left_col + click_target.text_col));
            }
            drawn_column
                .or_else(|| {
                    crate::primitives::display_width::visual_column_of(
                        &state.buffer,
                        target_position,
                    )
                })
                .map(GoalColumn::walked)
        });

        // Everything above decides where the click puts a caret — byte,
        // goal column, virtual line — and is the same for a plain click and
        // an Alt-click. They differ only in what they do with it: a plain
        // click moves the kept cursor there, an Alt-click adds one there.
        if add_cursor {
            return self.toggle_cursor_at_click(
                split_id,
                target_position,
                new_sticky_column,
                virtual_lines_below,
            );
        }

        // Move cursor to clicked position (respect shift for selection)
        let new_anchor = if extend_selection {
            Some(old_anchor.unwrap_or(old_position))
        } else if deselect_on_move {
            None
        } else {
            old_anchor
        };

        let move_event = Event::MoveCursor {
            cursor_id: kept_cursor_id,
            old_position,
            new_position: target_position,
            old_anchor,
            new_anchor,
            old_sticky_column,
            new_sticky_column,
        };

        // The removals (see the cursor snapshot above) and the move are one
        // `Batch`. Removing a cursor is a write action, so unlike the lone
        // `MoveCursor` a click used to log, a collapsing click is an undo
        // step — `Ctrl+Z` brings the cursors back — and it truncates redo,
        // exactly as `Esc` does today.
        let mut events: Vec<Event> = removed_cursors;
        let event = if events.is_empty() {
            move_event
        } else {
            events.push(move_event);
            Event::Batch {
                events,
                description: "Click".to_string(),
            }
        };

        self.active_event_log_mut().append(event.clone());
        self.apply_event_to_active_buffer(&event);
        // Position history follows the move, not the removals.
        let moved = match &event {
            Event::Batch { events, .. } => events.last().expect("the batch ends with the move"),
            other => other,
        };
        self.settle_clicked_caret(
            split_id,
            kept_cursor_id,
            target_position,
            new_anchor.unwrap_or(target_position),
            virtual_lines_below,
            moved,
        );

        Ok(())
    }

    /// Whether a press with `modifiers` on `buffer_id` is an Alt-click that
    /// adds (or removes) a cursor, rather than a plain click. Only a bare
    /// Alt: Shift and Ctrl keep their meaning of extending the selection.
    /// Where extra cursors would be invisible or meaningless
    /// (`buffer_takes_extra_cursors`) it is a plain click — including for
    /// click counting, so that is asked here too (`press_pane_content`).
    pub(crate) fn alt_click_adds_cursor(
        &self,
        modifiers: crossterm::event::KeyModifiers,
        buffer_id: BufferId,
    ) -> bool {
        use crossterm::event::KeyModifiers;
        modifiers.contains(KeyModifiers::ALT)
            && !modifiers.intersects(KeyModifiers::SHIFT | KeyModifiers::CONTROL)
            && self.buffer_takes_extra_cursors(buffer_id)
    }

    /// What every click that places a caret does once its event is applied:
    /// keep the rows under the pointer, record the place in position history,
    /// park the cursor on the clicked virtual line, and arm a selection drag
    /// anchored at `drag_anchor`. A plain click and an Alt-click differ only
    /// in the event — which cursor ends up at `head`, moved or added.
    fn settle_clicked_caret(
        &mut self,
        split_id: crate::model::event::LeafId,
        cursor_id: crate::model::event::CursorId,
        head: usize,
        drag_anchor: usize,
        virtual_lines_below: usize,
        placed: &crate::model::event::Event,
    ) {
        // The click named a cell on screen: keep the rows where they are
        // rather than applying the scroll-off margin to a caret on an edge
        // row, which scrolled the text out from under the pointer (#3407).
        // The margin comes back with the next key that moves the caret.
        if let Some(view_state) = self
            .active_window_mut()
            .split_view_states_mut()
            .get_mut(&split_id)
        {
            view_state
                .buffer_tab_state_mut()
                .viewport
                .hold_rows_while_head_at(head);
        }
        self.track_cursor_movement(placed);
        // A virtual line below the buffer end is transient cursor state, not
        // carried by events (see Cursor::virtual_lines_below).
        if virtual_lines_below > 0 {
            if let Some(cursor) = self.active_cursors_mut().get_mut(cursor_id) {
                cursor.virtual_lines_below = virtual_lines_below;
            }
        }
        // Start text selection drag for potential mouse drag
        self.active_window_mut().mouse_state.drag = Some(
            crate::app::types::PointerDrag::Selection(crate::app::types::SelectionDrag {
                pane: split_id,
                anchor: Some(drag_anchor),
                word_end: None,
            }),
        );
    }

    /// Alt-click: add a cursor where the click puts a caret, or remove the
    /// cursor already there (or whose selection covers the click).
    ///
    /// The caret — `position`, `sticky_column`, `virtual_lines_below` — is
    /// the one [`Self::handle_editor_click`] computes for a plain click, so
    /// with virtual space on the new cursor lands past the end of the line
    /// where the click was, as a plain click's would.
    ///
    /// The added cursor becomes the primary, and the press arms a selection
    /// drag anchored at it, so Alt-drag selects with the new cursor while the
    /// others keep theirs. Removing is refused for the last cursor — there
    /// is always one — and then the click does nothing.
    ///
    /// Both are single logged events, so `Ctrl+Z` takes back one click at a
    /// time.
    fn toggle_cursor_at_click(
        &mut self,
        split_id: crate::model::event::LeafId,
        position: usize,
        sticky_column: Option<GoalColumn>,
        virtual_lines_below: usize,
    ) -> AnyhowResult<()> {
        use crate::model::cursor::Cursor;
        use crate::model::event::Event;
        use crate::model::virtual_space::cursor_virtual_offset;

        // The caret the click names, as a cursor — what is added, and what
        // the live cursors are compared with: same byte and the same offset
        // into virtual space, the key cursor dedup merges on.
        let mut caret = Cursor::new(position);
        caret.sticky_column = sticky_column;
        caret.virtual_lines_below = virtual_lines_below;

        let existing = {
            let state = self.active_state();
            let mode = state.buffer_settings.virtual_space;
            let offset = |c: &Cursor| cursor_virtual_offset(mode, &state.buffer, c);
            let caret_offset = offset(&caret);
            let in_virtual_space = caret_offset != (0, 0);
            // A click on a cursor, or anywhere inside its selection, hits
            // that cursor — as in VS Code. Adding a caret inside a selection
            // instead would leave two overlapping cursors that never merge,
            // and every keystroke after would land twice. A click out in
            // virtual space is past every selection's text. Lowest id first,
            // so which of several stacked cursors goes does not depend on
            // hash order.
            self.active_cursors()
                .iter()
                .filter(|(_, c)| match c.anchor {
                    Some(_) => {
                        !in_virtual_space
                            && (c.selection_start()..=c.selection_end()).contains(&position)
                    }
                    None => c.position == position && offset(c) == caret_offset,
                })
                .min_by_key(|(id, _)| id.0)
                .map(|(id, c)| (id, *c))
        };

        let cursors = self.active_cursors();
        let (event, added) = match existing {
            Some(_) if cursors.count() <= 1 => return Ok(()),
            Some((cursor_id, c)) => (Event::remove_cursor(cursor_id, &c), None),
            None => {
                let id = cursors.next_id();
                (Event::add_cursor(id, &caret), Some(id))
            }
        };

        self.active_event_log_mut().append(event.clone());
        self.apply_event_to_active_buffer(&event);

        match added {
            Some(id) => self.settle_clicked_caret(
                split_id,
                id,
                position,
                position,
                virtual_lines_below,
                &event,
            ),
            None => self.active_window_mut().mouse_state.drag = None,
        }
        Ok(())
    }
}

/// The modifiers held with a click, as the `mouse_click` hook spells them:
/// `"ctrl"`, `"alt"` and `"shift"`, in that order, joined by `+`
/// (`"ctrl+shift"`), and `""` for none.
pub(crate) fn mouse_click_modifiers(modifiers: crossterm::event::KeyModifiers) -> String {
    use crossterm::event::KeyModifiers;
    [
        (KeyModifiers::CONTROL, "ctrl"),
        (KeyModifiers::ALT, "alt"),
        (KeyModifiers::SHIFT, "shift"),
    ]
    .into_iter()
    .filter(|(m, _)| modifiers.contains(*m))
    .map(|(_, name)| name)
    .collect::<Vec<_>>()
    .join("+")
}

#[cfg(test)]
mod tests {
    use super::mouse_click_modifiers;
    use crossterm::event::KeyModifiers;

    /// Every modifier held with a click reaches the hook, not just Shift
    /// (#3932).
    #[test]
    fn mouse_click_modifiers_names_every_held_modifier() {
        assert_eq!(mouse_click_modifiers(KeyModifiers::NONE), "");
        assert_eq!(mouse_click_modifiers(KeyModifiers::SHIFT), "shift");
        assert_eq!(mouse_click_modifiers(KeyModifiers::CONTROL), "ctrl");
        assert_eq!(mouse_click_modifiers(KeyModifiers::ALT), "alt");
        assert_eq!(
            mouse_click_modifiers(KeyModifiers::CONTROL | KeyModifiers::SHIFT),
            "ctrl+shift"
        );
        assert_eq!(
            mouse_click_modifiers(KeyModifiers::SHIFT | KeyModifiers::ALT | KeyModifiers::CONTROL),
            "ctrl+alt+shift"
        );
    }
}
