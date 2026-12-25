//! The split grid's behaviour.
//!
//! **There is no chrome component here any more.** Every surface a pane has —
//! its dividers, its tab strip with the split controls on it, both scrollbars,
//! its content, and the buffer-group grid a pane can hold inside that content
//! — is a node in the shell's tree (`view::shell::splits`), keyed by the pane
//! it belongs to. What is left in this file is what those nodes dispatch to:
//! the handlers themselves, which take a pane and a cell and do the work.
//!
//! Each of them used to open by asking every recorded rectangle in turn
//! whether it contained the point, because a `LayoutBox` is a rectangle and
//! the pane's identity had to be recovered from it. A node has that identity.
//! What the handlers still read back is geometry that is genuinely a record of
//! the last paint — where a scrollbar's thumb ended up, where the tab renderer
//! put each tab — and the pane's own content rectangle, which is read from the
//! node that defines it.

use crate::app::types::{HoverTarget, PointerDrag, SelectionDrag, TabContextMenu};
use crate::app::BufferId;
use crate::input::keybindings::Action;
use crate::model::cursor::GoalColumn;
use crate::model::event::{CursorId, LeafId, SplitDirection};
use anyhow::Result as AnyhowResult;
use fresh_i18n::t;

use super::Editor;

impl Editor {
    /// Double-click on a split's content rect: the Splits component's
    /// `chrome:editor` arm (moved from the old post-walk scan).
    pub(super) fn handle_split_double_click(
        &mut self,
        split_id: LeafId,
        buffer_id: BufferId,
        byte: Option<usize>,
        col: u16,
        row: u16,
    ) -> AnyhowResult<()> {
        // Double-clicked on an editor split. A LIVE terminal grid has
        // no selection model of its own — select the word through the
        // same implicit-scrollback detour a drag uses (the first
        // press of the pair already focused the split; with
        // `mouse_drag_selects` off the grid stays inert). A terminal
        // in read-only scrollback is an ordinary buffer view: fall
        // through so double-click selects the word.
        if self.active_window().is_terminal_buffer(buffer_id)
            && !self
                .active_window()
                .split_terminal_scrollback(split_id, buffer_id)
        {
            if self.config.terminal.mouse_drag_selects {
                return self.begin_terminal_grid_word_selection(split_id, buffer_id, col, row);
            }
            self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Terminal;
            return Ok(());
        }

        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;

        // Position cursor at click location and select word
        self.handle_editor_double_click(byte, split_id, buffer_id)
    }

    /// Handle double-click in editor content area - selects the word under
    /// cursor. `byte` is where the press landed, as the pane's leaf answered
    /// it (`Event::text_byte`); `None` is a pane with nothing to select in.
    fn handle_editor_double_click(
        &mut self,
        byte: Option<usize>,
        split_id: LeafId,
        buffer_id: BufferId,
    ) -> AnyhowResult<()> {
        use crate::model::event::Event;

        // Fixed panels (toolbars, headers) are inert — no click focus,
        // no selection. Scrollable group panels still accept clicks even
        // when their cursor is hidden.
        if self.active_window().is_non_scrollable_buffer(buffer_id) {
            return Ok(());
        }

        // Focus this split
        self.focus_split(split_id, buffer_id);

        let leaf_id = split_id;
        let Some(target_position) = byte else {
            return Ok(());
        };

        let primary_cursor_id = self
            .active_window()
            .buffers
            .splits()
            .and_then(|(_, vs)| vs.get(&leaf_id))
            .map(|vs| vs.buffer_tab_state().cursors.primary_id())
            .unwrap_or(CursorId(0));
        let event = Event::MoveCursor {
            cursor_id: primary_cursor_id,
            old_position: 0,
            new_position: target_position,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        };

        if let Some(event_log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
            event_log.append(event.clone());
        }
        self.active_window_mut()
            .apply_event_to_buffer(buffer_id, leaf_id, &event);

        // Now select the word under cursor
        self.handle_action(Action::SelectWord)?;

        // Set up drag state so subsequent drag events extend selection word-by-word
        if let Some(cursor) = self
            .active_window()
            .split_view_states()
            .get(&leaf_id)
            .map(|vs| vs.buffer_tab_state().cursors.primary())
        {
            // Store both edges of the selected word so we can use the appropriate
            // anchor when dragging forward (use word start) vs backward (use word end).
            let sel_start = cursor.selection_start();
            let sel_end = cursor.selection_end();
            self.active_window_mut().mouse_state.drag =
                Some(PointerDrag::Selection(SelectionDrag {
                    pane: split_id,
                    anchor: Some(sel_start),
                    word_end: Some(sel_end),
                }));
        }

        Ok(())
    }

    /// Triple-click on a split's content rect: the Splits component's
    /// `chrome:editor` arm (moved from the old hand-ordered ladder).
    pub(super) fn handle_split_triple_click(
        &mut self,
        split_id: LeafId,
        buffer_id: BufferId,
        byte: Option<usize>,
        col: u16,
        row: u16,
    ) -> AnyhowResult<()> {
        // Live grid: select the line via the implicit-scrollback
        // detour (see double-click above); scrollback view: ordinary
        // buffer, select the line.
        if self.active_window().is_terminal_buffer(buffer_id)
            && !self
                .active_window()
                .split_terminal_scrollback(split_id, buffer_id)
        {
            if self.config.terminal.mouse_drag_selects {
                return self.begin_terminal_grid_line_selection(split_id, buffer_id, col, row);
            }
            return Ok(());
        }

        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::Normal;

        // Use the same pattern as handle_editor_double_click:
        // first focus and position cursor, then select line
        self.handle_editor_triple_click(byte, split_id, buffer_id)
    }

    /// Handle triple-click in editor content area - selects the entire line
    /// under cursor. `byte` is where the press landed, as the pane's leaf
    /// answered it.
    fn handle_editor_triple_click(
        &mut self,
        byte: Option<usize>,
        split_id: LeafId,
        buffer_id: BufferId,
    ) -> AnyhowResult<()> {
        use crate::model::event::Event;

        if self.active_window().is_non_scrollable_buffer(buffer_id) {
            return Ok(());
        }

        // Focus this split
        self.focus_split(split_id, buffer_id);

        let leaf_id = split_id;
        let Some(target_position) = byte else {
            return Ok(());
        };

        let primary_cursor_id = self
            .active_window()
            .buffers
            .splits()
            .and_then(|(_, vs)| vs.get(&leaf_id))
            .map(|vs| vs.buffer_tab_state().cursors.primary_id())
            .unwrap_or(CursorId(0));
        let event = Event::MoveCursor {
            cursor_id: primary_cursor_id,
            old_position: 0,
            new_position: target_position,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        };

        if let Some(event_log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
            event_log.append(event.clone());
        }
        self.active_window_mut()
            .apply_event_to_buffer(buffer_id, leaf_id, &event);

        // Now select the entire line
        self.handle_action(Action::SelectLine)?;

        Ok(())
    }

    /// Where the body — the split grid — is, read off the tree that placed
    /// it. `None` before the first frame.
    pub(crate) fn body_area(&self) -> Option<ratatui::layout::Rect> {
        let ui = self.shell_ui.as_ref()?;
        let last = self.active_chrome().last_frame;
        let size = ratatui::layout::Rect::new(0, 0, last.width, last.height);
        crate::view::shell::frame::regions_of(ui, size)
            .into_iter()
            .find(|(r, _)| *r == crate::view::shell::frame::HostRegion::Body)
            .map(|(_, rect)| rect)
    }

    /// Where the dividers are, read off the tree that placed them: every
    /// container of the grid and of the active groups' grids, as
    /// `(container, direction, x, y, length)`.
    pub(crate) fn separator_rects(
        &self,
    ) -> Vec<(
        crate::model::event::ContainerId,
        crate::model::event::SplitDirection,
        u16,
        u16,
        u16,
    )> {
        let Some(ui) = self.shell_ui.as_ref() else {
            return Vec::new();
        };
        let win = self.active_window();
        let Some((mgr, _)) = win.buffers.splits() else {
            return Vec::new();
        };
        let last = self.active_chrome().last_frame;
        let size = ratatui::layout::Rect::new(0, 0, last.width, last.height);
        let groups = win.pane_groups();
        crate::view::shell::splits::separator_rects_of(ui, mgr.root(), groups.values(), size)
    }

    /// Where `pane`'s bar's thumb is, on the track the tree laid the bar out
    /// to: `(start, end, track)` in the bar's own cells — from the facts the
    /// bar's leaf paints with and the same arithmetic
    /// (`BarFacts::thumb`), so a press and the picture cannot disagree.
    /// `None` for a pane with no such bar.
    pub(crate) fn bar_thumb(
        &self,
        pane: LeafId,
        axis: fresh_ui::Axis,
    ) -> Option<(usize, usize, usize)> {
        let facts = self.active_window().panes.get(&pane)?.bar(axis)?;
        let rect = match axis {
            fresh_ui::Axis::Vertical => self.pane_vscroll_rect(pane)?,
            fresh_ui::Axis::Horizontal => self.pane_hscroll_rect(pane)?,
        };
        let track = match axis {
            fresh_ui::Axis::Vertical => rect.height,
            fresh_ui::Axis::Horizontal => rect.width,
        };
        if track == 0 {
            return None;
        }
        let (start, end) = facts.thumb(track);
        Some((usize::from(start), usize::from(end), usize::from(track)))
    }

    pub(crate) fn handle_click_scrollbar(
        &mut self,
        pane: LeafId,
        col: u16,
        row: u16,
    ) -> Option<AnyhowResult<()>> {
        // **Which pane is the node's, and so is where its bar is, and so is
        // the thumb**: read from the bar's own facts (`bar_thumb`).
        let (split_id, scrollbar_rect) = (pane, self.pane_vscroll_rect(pane)?);
        let buffer_id = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.pane_buffer(pane))?;
        let is_on_thumb = {
            let (start, end, _) = self.bar_thumb(pane, fresh_ui::Axis::Vertical)?;
            let relative_row = row.saturating_sub(scrollbar_rect.y) as usize;
            relative_row >= start && relative_row < end
        };

        self.focus_split(split_id, buffer_id);
        // Grabbing the scrollbar of a drag-parked terminal scrollback view is
        // scrollback *reading* — convert the implicit visit to an explicit one
        // (no-op otherwise).
        self.active_window_mut()
            .set_split_terminal_drag_scrollback(split_id, buffer_id, false);
        if is_on_thumb {
            use crate::app::types::{VerticalGrab, VerticalScroll};
            let from = if self.active_window().is_composite_buffer(buffer_id) {
                self.active_window()
                    .composite_view_states
                    .get(&(split_id, buffer_id))
                    .map(|vs| VerticalScroll::Composite {
                        scroll_row: vs.scroll_row,
                    })
            } else {
                self.windows
                    .get(&self.active_window)
                    .and_then(|w| w.buffers.splits())
                    .and_then(|(_, vs)| vs.get(&split_id))
                    .map(|vs| VerticalScroll::Buffer {
                        top_byte: vs.buffer_tab_state().viewport.top_byte(),
                        view_line_offset: vs.buffer_tab_state().viewport.top_view_line_offset(),
                    })
            };
            self.active_window_mut().mouse_state.drag = Some(PointerDrag::VerticalScrollbar {
                pane: split_id,
                grab: from.map(|from| VerticalGrab { row, from }),
            });
        } else {
            self.active_window_mut().mouse_state.drag = Some(PointerDrag::VerticalScrollbar {
                pane: split_id,
                grab: None,
            });
            if let Err(e) = self.active_window_mut().handle_scrollbar_jump(
                col,
                row,
                split_id,
                buffer_id,
                scrollbar_rect,
            ) {
                return Some(Err(e));
            }
            // The thumb jumped to the pointer, so the pointer is on the thumb
            // now — and the tree will not say so again until the pointer
            // moves. Written to the tree's field, since that is where this
            // bar's hover comes from and it would otherwise still read
            // `ScrollbarTrack` from the move that preceded the click.
            self.shell_hover = Some(HoverTarget::ScrollbarThumb(split_id));
        }
        Some(Ok(()))
    }

    /// The horizontal bar's range, in columns: the widest line, and how many
    /// columns of text the pane shows beside its gutter. Both are the bar's
    /// own facts, so a press, a drag and the thumb all measure one range.
    fn hbar_extent(&self, pane: LeafId) -> Option<(usize, usize)> {
        let facts = self
            .active_window()
            .panes
            .get(&pane)?
            .bar(fresh_ui::Axis::Horizontal)?;
        let crate::view::shell::buffer_host::BarWindow::Cells(visible) = facts.window else {
            return None;
        };
        Some((facts.content as usize, visible as usize))
    }

    pub(crate) fn handle_click_horizontal_scrollbar(
        &mut self,
        pane: LeafId,
        col: u16,
        _row: u16,
    ) -> Option<AnyhowResult<()>> {
        // The bar is the tree's and the buffer is the window's; the thumb
        // and the content's width are the bar's own facts.
        let (split_id, hscrollbar_rect) = (pane, self.pane_hscroll_rect(pane)?);
        let buffer_id = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.pane_buffer(pane))?;
        let (max_content_width, visible_width) = self.hbar_extent(pane)?;
        let is_on_thumb = {
            let (start, end, _) = self.bar_thumb(pane, fresh_ui::Axis::Horizontal)?;
            let relative_col = col.saturating_sub(hscrollbar_rect.x) as usize;
            relative_col >= start && relative_col < end
        };

        self.focus_split(split_id, buffer_id);
        let grab = is_on_thumb
            .then(|| {
                self.windows
                    .get(&self.active_window)
                    .and_then(|w| w.buffers.splits())
                    .and_then(|(_, vs)| vs.get(&split_id))
                    .map(|vs| crate::app::types::HorizontalGrab {
                        col,
                        left_column: vs.buffer_tab_state().viewport.left_column,
                    })
            })
            .flatten();
        self.active_window_mut().mouse_state.drag = Some(PointerDrag::HorizontalScrollbar {
            pane: split_id,
            grab,
        });
        if !is_on_thumb {
            let relative_col = col.saturating_sub(hscrollbar_rect.x) as f64;
            let track_width = hscrollbar_rect.width as f64;
            let ratio = if track_width > 1.0 {
                (relative_col / (track_width - 1.0)).clamp(0.0, 1.0)
            } else {
                0.0
            };
            if let Some(vs) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&split_id)
            {
                let max_scroll = max_content_width.saturating_sub(visible_width);
                let target_col = (ratio * max_scroll as f64).round() as usize;
                vs.buffer_tab_state_mut().viewport.left_column = target_col.min(max_scroll);
                vs.buffer_tab_state_mut().viewport.set_skip_ensure_visible();
            }
        }
        Some(Ok(()))
    }

    /// A left press on a pane's content: place the caret, select the word, or
    /// select the line — or toggle a fold, when the cell is a folded line's
    /// gutter indicator, which is checked first and was checked first when it
    /// lived pre-walk.
    ///
    /// The pane comes from the node. The content rectangle comes from that
    /// same node, read back from the laid-out tree: click-to-byte projects
    /// through the view pipeline and needs the extent. It used to come from
    /// whichever recorded rectangle happened to contain the point.
    pub(crate) fn press_pane_content(
        &mut self,
        pane: LeafId,
        byte: Option<usize>,
        col: u16,
        row: u16,
        clicks: u8,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        // The pane's content is a live terminal that wants the mouse, or a
        // Ctrl+Click on a path it printed. Both are the content's, and both
        // come before placing a caret — the same order they had when they sat
        // between the tree and the legacy walk, back when a box did this.
        if let Some(ev) = self.shell_pointer_event.map(|(ev, _)| ev) {
            if let Some(r) = self.pane_content_takes_pointer(col, row, ev) {
                r?;
                return Ok(());
            }
        }
        // Alt-click toggles a cursor at the cell, and every press of a quick
        // run toggles again: a second Alt-click on the same cell removes the
        // cursor the first added rather than selecting a word. Where Alt-click
        // is a plain click, a quick second one is a double-click as usual.
        let alt_click = self
            .active_window()
            .pane_buffer(pane)
            .is_some_and(|buffer| self.alt_click_adds_cursor(modifiers, buffer));
        let clicks = if alt_click { 1 } else { clicks };
        if clicks >= 2 {
            if let Some((buffer_id, byte_pos)) = self.fold_toggle_line_at_screen_position(col, row)
            {
                self.active_window_mut()
                    .toggle_fold_at_byte(buffer_id, byte_pos);
                return Ok(());
            }
        }
        let (Some(buffer_id), Some(content_rect)) = (
            self.active_window().pane_buffer(pane),
            self.pane_content_rect(pane),
        ) else {
            return Ok(());
        };
        match clicks {
            1 => self.handle_editor_click(byte, col, row, pane, buffer_id, content_rect, modifiers),
            2 => self.handle_split_double_click(pane, buffer_id, byte, col, row),
            _ => self.handle_split_triple_click(pane, buffer_id, byte, col, row),
        }
    }

    /// The pane's content captured the pointer on its press and this is a
    /// move of it: a selection drag if the press armed one, a live
    /// terminal's own drag if it is forwarding, and nothing otherwise.
    ///
    /// The one place a content drag is decided. It was
    /// `PointerGrab::TextSelection` and `TerminalSelectPending` in the
    /// legacy walk, ranked against the other grabs by a flag ladder — the
    /// node holds the pointer now, so the move comes back to the pane the
    /// press was on and there is nothing to rank.
    pub(crate) fn drag_pane_content(
        &mut self,
        pane: LeafId,
        col: u16,
        row: u16,
    ) -> AnyhowResult<()> {
        // A live terminal that wants the mouse takes the motion, as it took
        // the press.
        if let Some(ev) = self.shell_pointer_event.map(|(ev, _)| ev) {
            if let Some(r) = self.pane_content_takes_pointer(col, row, ev) {
                r?;
                return Ok(());
            }
        }
        // Text selection in the buffer, or a scrollbar behind the overlay
        // prompt: swallowed while the overlay is up, so the buffer stays put.
        if self.overlay_prompt_active() {
            return Ok(());
        }
        // **A described page sweeps its own selection.** Its pane has no
        // screen-to-byte projection — the content is the panel's subtree, not
        // the buffer's leaf — so the buffer's drag below could not answer
        // where the pointer is in the text. The page's own window can, and
        // does; this returns true for any page pane, selecting or not, so the
        // buffer path never runs over one.
        if self.drag_moved_the_page_selection(pane, col, row) {
            return Ok(());
        }
        match self.active_window().mouse_state.drag {
            // The press landed on a live terminal grid and this is the first
            // motion: selection intent. Drop the split into read-only
            // scrollback and start a text-selection drag anchored at the
            // press.
            Some(PointerDrag::TerminalPress {
                pane: split_id,
                buffer,
                col: ocol,
                row: orow,
            }) if split_id == pane => {
                self.begin_terminal_grid_selection(split_id, buffer, ocol, orow, col, row)
            }
            Some(PointerDrag::Selection(drag)) if drag.pane == pane => {
                self.handle_text_selection_drag(drag, col, row)
            }
            _ => Ok(()),
        }
    }

    /// The pane's content released the pointer it captured: whatever drag
    /// the press armed is over. The selection it made stays.
    pub(crate) fn release_pane_content(&mut self, _pane: LeafId) {
        self.active_window_mut().mouse_state.drag = None;
    }

    /// Move the keyboard to a pane, without placing a caret in it.
    ///
    /// What [`Self::press_pane_content`] does before it turns the cell into a
    /// byte — and all of it a pane showing a described plugin panel wants,
    /// because a panel has no text to put a caret in.
    pub(crate) fn focus_pane(&mut self, pane: LeafId) {
        if let Some(buffer) = self.active_window().pane_buffer(pane) {
            self.focus_split(pane, buffer);
        }
    }

    /// Where the shell laid this pane's content out.
    pub fn pane_content_rect(&self, pane: LeafId) -> Option<ratatui::layout::Rect> {
        self.pane_part_rect(crate::view::shell::splits::content_key(pane))
    }

    /// Where the shell laid this pane's vertical scrollbar, or `None` when the
    /// pane has no bar.
    ///
    /// **`None` is "no bar", which is what a zero-width record meant.**
    /// `pane_interior` places all three parts whether or not the pane has
    /// them and gives the missing ones a width of zero; `rect_of` drops a
    /// zero-size element. So the two spellings of "there is no scrollbar
    /// here" — a zero-width `Rect` in `split_areas` and a `None` from the
    /// tree — say the same thing, and every caller of these already had to
    /// handle it.
    pub fn pane_vscroll_rect(&self, pane: LeafId) -> Option<ratatui::layout::Rect> {
        self.pane_part_rect(crate::view::shell::splits::vscroll_key(pane))
    }

    /// The same, for the horizontal bar.
    pub fn pane_hscroll_rect(&self, pane: LeafId) -> Option<ratatui::layout::Rect> {
        self.pane_part_rect(crate::view::shell::splits::hscroll_key(pane))
    }

    fn pane_part_rect(&self, key: fresh_ui::Key) -> Option<ratatui::layout::Rect> {
        crate::view::shell::rect_of(
            self.shell_ui.as_ref()?,
            &key,
            ratatui::layout::Rect::new(
                0,
                0,
                self.active_chrome().last_frame.width,
                self.active_chrome().last_frame.height,
            ),
        )
    }

    /// The pane whose **content** covers a screen cell, and that content's
    /// rectangle.
    ///
    /// **One implementation, and the rectangle is the tree's.** Four places
    /// scanned `split_areas` for a content rect containing the cell, each
    /// writing the comparison out again and two of them wanting the rectangle
    /// they found on the way — a recorded list standing in for a layout the
    /// shell already owns.
    ///
    /// Deliberately containment and not `Ui::hit_test`: the question here is
    /// "which pane's content covers this cell", which is not "what would a
    /// click hit". A popup over the cell changes the second answer and must
    /// not change the first — the plugin `mouse_move` hook converts screen
    /// coordinates to content coordinates with it, and the LSP hover probe has
    /// its own popup guard.
    pub(crate) fn pane_content_at(
        &self,
        col: u16,
        row: u16,
    ) -> Option<(LeafId, ratatui::layout::Rect)> {
        let leaves = self
            .windows
            .get(&self.active_window)?
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.visible_leaves())?;
        leaves.into_iter().find_map(|(pane, _)| {
            let r = self.pane_content_rect(pane)?;
            crate::app::chrome::in_rect(col, row, r).then_some((pane, r))
        })
    }

    /// The gutter width a pane's last text pass drew, in cells — what every
    /// cell-to-byte question about the pane's content subtracts.
    ///
    /// **The pane's, not the buffer's.** The buffer's shared `margins` hold
    /// whichever pane showing it was reconciled last, so with one buffer in
    /// two panes that draw different gutters (Markdown dual mode's source
    /// and preview) they answer for the other pane (#3877). The shared value
    /// is only the fallback for a pane no pass has settled yet.
    pub(crate) fn pane_gutter_width(&self, pane: LeafId, buffer: BufferId) -> u16 {
        if let Some(view) = self.active_window().pane_view(pane) {
            return view.gutter_width;
        }
        self.active_window()
            .buffers
            .get(&buffer)
            .map(|s| s.margins.left_total_width() as u16)
            .unwrap_or(0)
    }

    /// The pane whose tab strip covers a screen cell.
    ///
    /// A pane with no strip has none — which is the whole point: the caller
    /// that guessed this row as "the content's, minus one" named the row above
    /// the pane for every such pane.
    pub(crate) fn pane_strip_at(&self, col: u16, row: u16) -> Option<LeafId> {
        let ui = self.shell_ui.as_ref()?;
        let frame = ratatui::layout::Rect::new(
            0,
            0,
            self.active_chrome().last_frame.width,
            self.active_chrome().last_frame.height,
        );
        let leaves = self
            .windows
            .get(&self.active_window)?
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.visible_leaves())?;
        leaves.into_iter().find_map(|(pane, _)| {
            let strip = crate::view::shell::rect_of(
                ui,
                &crate::view::shell::splits::tabs_key(pane),
                frame,
            )?;
            crate::app::chrome::in_rect(col, row, strip).then_some(pane)
        })
    }

    /// Where the pane showing this buffer laid its content out.
    ///
    /// The three callers that wanted this scanned `split_areas` for an entry
    /// whose buffer matched and took the rectangle beside it — a lookup that
    /// answered "which pane" from the painter's record of the last frame when
    /// the split model already knows. The model says which pane, the tree says
    /// where it is.
    ///
    /// A buffer mounted in no visible pane has no rectangle, which is what an
    /// absent entry meant.
    pub fn pane_content_rect_for_buffer(
        &self,
        buffer_id: crate::app::BufferId,
    ) -> Option<ratatui::layout::Rect> {
        let pane = self
            .windows
            .get(&self.active_window)?
            .buffers
            .splits()
            .map(|(mgr, _)| mgr.visible_leaves())?
            .into_iter()
            .find_map(|(pane, bid)| (bid == buffer_id).then_some(pane))?;
        self.pane_content_rect(pane)
    }

    /// The terminal a screen cell is over, and the rectangle its grid occupies.
    ///
    /// The terminal's own mouse handling lives on `impl Window`, which cannot
    /// see the tree, so this is asked here and the answer travels down. It was
    /// `Window::get_terminal_content_area_at_position`, a third scan of
    /// `split_areas`.
    pub(crate) fn terminal_pane_at(
        &self,
        col: u16,
        row: u16,
    ) -> Option<(crate::app::BufferId, ratatui::layout::Rect)> {
        let (pane, rect) = self.pane_content_at(col, row)?;
        let win = self.windows.get(&self.active_window)?;
        let buffer_id = win.pane_buffer(pane)?;
        win.is_terminal_buffer(buffer_id)
            .then_some((buffer_id, rect))
    }

    /// Whether the pointer is on a pane's scrollbar thumb or its track.
    ///
    /// The pane comes from the node, **and so does the bar**; the thumb's
    /// extent is the recorded read of the scroll state, which is what makes
    /// this a lookup rather than a calculation.
    pub(crate) fn scrollbar_hover(&self, pane: LeafId, row: u16) -> Option<HoverTarget> {
        let bar = self.pane_vscroll_rect(pane)?;
        let (thumb_start, thumb_end, _) = self.bar_thumb(pane, fresh_ui::Axis::Vertical)?;
        let rel = row.saturating_sub(bar.y) as usize;
        Some(match rel >= thumb_start && rel < thumb_end {
            true => HoverTarget::ScrollbarThumb(pane),
            false => HoverTarget::ScrollbarTrack(pane, rel as u16),
        })
    }

    /// Where `pane`'s tabs landed, read off the laid-out tree, in the order
    /// the pane opens them. A tab scrolled off the strip is not listed.
    ///
    /// What `TabLayout::tabs` recorded, for the readers that want geometry
    /// rather than a press: the drag's drop zone, the web's tab bar, and the
    /// tests that aim a click at a tab.
    pub fn tab_rects(&self, pane: LeafId) -> Vec<crate::view::shell::tabs::TabRect> {
        let Some(ui) = self.shell_ui.as_ref() else {
            return Vec::new();
        };
        let targets: Vec<crate::view::split::TabTarget> = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.splits())
            .and_then(|(mgr, vs)| {
                vs.get(&pane).map(|v| v.open_buffers.clone()).or_else(|| {
                    mgr.buffer_for_split(pane)
                        .map(|b| vec![crate::view::split::TabTarget::Buffer(b)])
                })
            })
            .unwrap_or_default();
        let f = self.active_chrome().last_frame;
        crate::view::shell::tabs::rects(
            ui,
            ratatui::layout::Rect::new(0, 0, f.width, f.height),
            pane,
            &targets,
        )
    }

    /// Pan a pane's tab strip by `delta` notches.
    ///
    /// **A message to the window, not a number the editor keeps.** This used
    /// to add to `SplitViewState::tab_scroll_offset` and clamp it against a
    /// second measurement of every tab; the strip is a window now, so the
    /// editor asks it to move and the window says how far it can. The wheel
    /// is still the editor's — it dismisses the transient popups and fires
    /// the plugin hook on its way — which is why it is a fact at all.
    pub(crate) fn pan_pane_tab_strip(&mut self, pane: LeafId, delta: i32) {
        let step = crate::view::shell::tabs::TAB_SCROLL_STEP_COLUMNS as i32;
        self.active_window()
            .tab_reveal_for(pane)
            .scroll_by(delta.signum() * step);
    }

    /// A right press on a tab raises its context menu, just below the cell
    /// pressed.
    ///
    /// Context menus only make sense for buffer tabs — groups are
    /// plugin-managed — which is what `as_buffer` is asking.
    pub(crate) fn open_tab_context_menu(
        &mut self,
        pane: LeafId,
        target: crate::view::split::TabTarget,
        col: u16,
        row: u16,
    ) {
        let Some(buffer_id) = target.as_buffer() else {
            self.active_window_mut().tab_context_menu = None;
            return;
        };
        let menu = self.tab_menu_for(pane, buffer_id, col, row + 1);
        self.active_window_mut().tab_context_menu = Some(menu);
    }

    /// The menu a tab offers: the editor's items, then the plugins' for a
    /// tab like it (one a file backs, or any). The terminal's right-press
    /// opens it at a cell; the web asks for its rows (`menu.rows`).
    pub(crate) fn tab_menu_for(
        &self,
        pane: LeafId,
        buffer_id: BufferId,
        x: u16,
        y: u16,
    ) -> TabContextMenu {
        let has_file = self.tab_file(buffer_id).is_some();
        let plugin_items = self.plugin_menu_entries(|placement| {
            matches!(placement,
                fresh_core::api::PluginContextMenuPlacement::Tab(scope) if scope.offers(has_file))
        });
        TabContextMenu::new(buffer_id, pane, x, y, plugin_items)
    }

    /// The `×` on a pane's strip.
    ///
    /// Closing a split is not undoable, so the press offers "Close split" /
    /// "Cancel" just below the button rather than acting — which needs the
    /// button's own cell, and that is now the node's rectangle instead of the
    /// `(row, start_col)` the painter recorded beside it.
    pub(crate) fn close_split_button(&mut self, pane: LeafId) {
        let Some(btn) = self.split_control_rect(&crate::view::shell::splits::close_key(pane))
        else {
            return;
        };
        // One popup at a time.
        self.active_window_mut().close_context_menus();
        self.active_window_mut().close_split_menu = Some(crate::app::types::CloseSplitMenu::new(
            pane,
            btn.x,
            btn.y + 1,
        ));
    }

    /// The `□` / `⧉` beside it: maximize this pane, or restore it.
    pub(crate) fn maximize_split_button(&mut self, pane: LeafId) {
        // Move focus to the clicked split before maximizing. Otherwise
        // a click on a non-active split's button leaves the active
        // split (now hidden by the maximize) silently capturing
        // keystrokes. Skip when already maximized: the unmaximize
        // click can only land on the maximized split, which is
        // already the active one.
        let already_maximized = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.splits())
            .map(|(mgr, _)| mgr.is_maximized())
            .unwrap_or(false);
        if !already_maximized {
            // What the pane shows decides how it takes focus: a buffer is
            // focused as ever, but a pane showing a group only becomes the
            // active pane — focusing the buffer tab behind the group would
            // switch the pane to it and drop the group from the screen.
            let shows = self
                .active_window()
                .split_view_states()
                .get(&pane)
                .map(|vs| vs.shown());
            match shows {
                Some(crate::view::split::Shown::Buffer(buffer_id)) => {
                    self.focus_split(pane, buffer_id);
                }
                Some(crate::view::split::Shown::Group { .. }) => {
                    self.active_window_mut()
                        .split_manager_mut()
                        .set_active_split(pane);
                }
                None => {}
            }
        }
        match self
            .active_window_mut()
            .split_manager_mut()
            .toggle_maximize_for(pane)
        {
            Ok(maximized) => {
                let msg = if maximized {
                    t!("split.maximized").to_string()
                } else {
                    t!("split.restored").to_string()
                };
                self.set_status_message(msg);
            }
            Err(e) => self.set_status_message(e),
        }
        // Maximize/restore changed every pane's geometry: reflow through
        // the single layout funnel, exactly as the keyboard/command
        // `toggle_maximize_split` does. Without this the mouse path left
        // every visible terminal at its pre-toggle PTY size and scroll-back
        // wrap column.
        // Maximize/restore changed every pane's geometry: reflow through
        // the single layout funnel, exactly as the keyboard/command
        // `toggle_maximize_split` does. Without this the mouse path left
        // every visible terminal at its pre-toggle PTY size and scroll-back
        // wrap column.
        self.relayout();
    }

    /// Where one of a pane's strip buttons is, read off the laid-out tree.
    fn split_control_rect(&self, key: &fresh_ui::Key) -> Option<ratatui::layout::Rect> {
        crate::view::shell::rect_of(
            self.shell_ui.as_ref()?,
            key,
            ratatui::layout::Rect::new(
                0,
                0,
                self.active_chrome().last_frame.width,
                self.active_chrome().last_frame.height,
            ),
        )
    }

    /// A tab's `×`: close the tab, or the group.
    pub(crate) fn close_tab_button(&mut self, pane: LeafId, target: crate::view::split::TabTarget) {
        match target {
            crate::view::split::TabTarget::Buffer(buffer_id) => {
                self.focus_split(pane, buffer_id);
                self.close_tab_in_split(buffer_id, pane);
            }
            crate::view::split::TabTarget::Group(group_leaf) => {
                self.close_buffer_group_by_leaf(group_leaf);
            }
        }
    }

    /// A press on a tab's name: activate it — sliding the content in from
    /// the side the tab is on — and, for a buffer, begin the drag that a
    /// motion past the threshold turns into a move.
    pub(crate) fn press_tab(
        &mut self,
        pane: LeafId,
        target: crate::view::split::TabTarget,
        at: (u16, u16),
    ) {
        let direction = self
            .active_window()
            .split_view_states()
            .get(&pane)
            .map(|vs| {
                let open = &vs.open_buffers;
                let cur = vs.active_target();
                let cur_idx = open.iter().position(|t| *t == cur);
                let new_idx = open.iter().position(|t| *t == target);
                match (cur_idx, new_idx) {
                    (Some(c), Some(n)) if n > c => 1,
                    (Some(c), Some(n)) if n < c => -1,
                    _ => 0,
                }
            })
            .unwrap_or(0);
        if let Some(area) = self.pane_or_group_content_rect(pane) {
            self.active_window_mut().animate_tab_switch(area, direction);
        }
        self.focus_tab(pane, target);
        // A pressed *buffer* tab also commits any preview and arms the drag
        // that a motion past the threshold turns into a move; a group's tab
        // has neither.
        if let crate::view::split::TabTarget::Buffer(buffer_id) = target {
            self.active_window_mut()
                .promote_buffer_from_preview(buffer_id);
            self.active_window_mut().mouse_state.drag = Some(PointerDrag::Tab(
                crate::app::types::TabDragState::new(buffer_id, pane, at),
            ));
        }
    }

    /// The `+` after the last tab: its menu, just below the cell pressed.
    /// Any tab context menu closes first so only one popup is visible.
    pub(crate) fn new_tab_button(&mut self, pane: LeafId, col: u16, row: u16) {
        self.active_window_mut().tab_context_menu = None;
        self.active_window_mut().new_tab_menu =
            Some(crate::app::types::NewTabMenu::new(pane, col, row + 1));
    }

    /// Execute a "+" new-tab popup menu action.
    pub(crate) fn execute_new_tab_menu_action(
        &mut self,
        item: crate::app::types::NewTabMenuItem,
        split_id: LeafId,
    ) -> AnyhowResult<()> {
        use crate::app::types::NewTabMenuItem;
        // Ensure the new buffer/terminal lands in the split whose "+" was
        // clicked: `open_terminal`/`new_buffer` act on the active split, so
        // focus that split first — as it stands, on the tab it already
        // shows. Focusing it through the buffer the split tree keeps for it
        // gave a file a comparison had borrowed a tab of its own (#3960).
        let _ = self.focus_split_active_tab(split_id);
        match item {
            NewTabMenuItem::NewTerminal => {
                self.open_terminal();
            }
            NewTabMenuItem::NewFile => {
                self.new_buffer();
            }
        }
        Ok(())
    }

    /// Execute a tab context menu action
    pub(crate) fn execute_tab_context_menu_action(
        &mut self,
        item: crate::app::types::TabContextMenuItem,
        buffer_id: BufferId,
        leaf_id: LeafId,
    ) -> AnyhowResult<()> {
        use crate::app::types::TabContextMenuItem;
        match item {
            TabContextMenuItem::Close => {
                self.close_tab_in_split(buffer_id, leaf_id);
            }
            TabContextMenuItem::CloseOthers => {
                self.close_other_tabs_in_split(buffer_id, leaf_id);
            }
            TabContextMenuItem::CloseToRight => {
                self.close_tabs_to_right_in_split(buffer_id, leaf_id);
            }
            TabContextMenuItem::CloseToLeft => {
                self.close_tabs_to_left_in_split(buffer_id, leaf_id);
            }
            TabContextMenuItem::CloseAll => {
                self.close_all_tabs_in_split(leaf_id);
            }
            TabContextMenuItem::CopyRelativePath => {
                self.copy_buffer_path(buffer_id, true);
            }
            TabContextMenuItem::CopyFullPath => {
                self.copy_buffer_path(buffer_id, false);
            }
            TabContextMenuItem::ExtractToNewWorkspace => {
                self.extract_tab_to_new_workspace(buffer_id);
            }
        }

        Ok(())
    }

    /// Execute a close-split confirmation choice. "Cancel" is a no-op (the menu
    /// was already dismissed by the caller); "Close split" runs the actual
    /// close.
    pub(super) fn execute_close_split_menu_action(
        &mut self,
        item: crate::app::types::CloseSplitMenuItem,
        split_id: LeafId,
    ) {
        use crate::app::types::CloseSplitMenuItem;
        match item {
            CloseSplitMenuItem::Cancel => {}
            CloseSplitMenuItem::CloseSplit => self.close_split_confirmed(split_id),
        }
    }

    /// Close a split for real (after the confirmation popup). Mirrors the
    /// keyboard "Close Split" command: close the pane, forget its terminal
    /// scrollback modes, and refocus whichever split becomes active.
    fn close_split_confirmed(&mut self, split_id: LeafId) {
        if let Err(e) = self
            .active_window_mut()
            .split_manager_mut()
            .close_split(split_id)
        {
            self.set_status_message(
                t!("error.cannot_close_split", error = e.to_string()).to_string(),
            );
            return;
        }
        // Drop the closed split from every terminal's scrollback set.
        self.active_window_mut()
            .forget_split_terminal_modes(split_id);
        // Refocus the surviving pane on the tab it already shows. Activating
        // the split tree's buffer for it gave a file a comparison had
        // borrowed a tab of its own, and dropped the pane out of the
        // comparison (#3960) — the keyboard "Close Split" never did this.
        let new_active = self.active_window().split_manager().active_split();
        let _ = self.focus_split_active_tab(new_active);
        // Closing a split gives its space back to the surviving panes — the
        // same reflow `close_active_split` runs. The refocus above only
        // resizes terminals when the *newly focused* buffer is one, so the
        // other surviving panes need the funnel.
        self.relayout();
        self.set_status_message(t!("split.closed").to_string());
    }

    /// Vertical scrollbar drag: relative thumb drag or track jump on the
    /// grabbed split. Reached from `UiFact::PaneScrollbarDrag` — the bar
    /// captured the pointer on its press, so the move is its own.
    pub(crate) fn handle_vscrollbar_drag(&mut self, col: u16, row: u16) -> AnyhowResult<()> {
        if let Some(PointerDrag::VerticalScrollbar {
            pane: dragging_split_id,
            grab,
        }) = self.active_window().mouse_state.drag
        {
            // The bar is where the tree put it, and the buffer is the one the
            // pane is showing — neither is a fact about the last paint. The
            // scan this replaces read both out of `split_areas`, one entry of
            // which is the pane being dragged.
            let bar = self.pane_vscroll_rect(dragging_split_id);
            let buffer = self
                .windows
                .get(&self.active_window)
                .and_then(|w| w.pane_buffer(dragging_split_id));
            if let (Some(bar), Some(buffer_id)) = (bar, buffer) {
                // A drag that started on the thumb moves relative to where it
                // was grabbed; one that started on the track jumps.
                match grab {
                    Some(grab) => self.active_window_mut().handle_scrollbar_drag_relative(
                        row,
                        grab,
                        dragging_split_id,
                        buffer_id,
                        bar,
                    )?,
                    None => self.active_window_mut().handle_scrollbar_jump(
                        col,
                        row,
                        dragging_split_id,
                        buffer_id,
                        bar,
                    )?,
                }
            }
        }
        Ok(())
    }

    /// Horizontal scrollbar drag: relative thumb drag or track jump on the
    /// grabbed split. Reached from `UiFact::PaneScrollbarDrag`, as above.
    pub(crate) fn handle_hscrollbar_drag(&mut self, col: u16, _row: u16) -> AnyhowResult<()> {
        if let Some(PointerDrag::HorizontalScrollbar {
            pane: dragging_split_id,
            grab,
        }) = self.active_window().mouse_state.drag
        {
            // The bar is the tree's, and the thumb and the content width are
            // the bar's own facts — read before the view state is borrowed
            // to move.
            let Some(bar) = self.pane_hscroll_rect(dragging_split_id) else {
                return Ok(());
            };
            let Some((max_content_width, visible_width)) = self.hbar_extent(dragging_split_id)
            else {
                return Ok(());
            };
            let Some((thumb_start, thumb_end, _)) =
                self.bar_thumb(dragging_split_id, fresh_ui::Axis::Horizontal)
            else {
                return Ok(());
            };
            {
                {
                    let hscrollbar_rect = &bar;
                    let track_width = hscrollbar_rect.width as f64;
                    if track_width <= 1.0 {
                        return Ok(());
                    }

                    if let Some(crate::app::types::HorizontalGrab {
                        col: drag_start_hcol,
                        left_column: drag_start_left_column,
                    }) = grab
                    {
                        // Relative drag from thumb - move proportionally to mouse offset
                        // Use thumb size to compute the correct ratio so thumb tracks with mouse
                        let col_offset = (col as i32) - (drag_start_hcol as i32);
                        if let Some(view_state) = self
                            .active_window_mut()
                            .split_view_states_mut()
                            .get_mut(&dragging_split_id)
                        {
                            let max_scroll = max_content_width.saturating_sub(visible_width);
                            if max_scroll > 0 {
                                let thumb_size = thumb_end.saturating_sub(thumb_start).max(1);
                                let track_travel = (track_width - thumb_size as f64).max(1.0);
                                let scroll_per_pixel = max_scroll as f64 / track_travel;
                                let scroll_offset =
                                    (col_offset as f64 * scroll_per_pixel).round() as i64;
                                let new_left =
                                    (drag_start_left_column as i64 + scroll_offset).max(0) as usize;
                                view_state.buffer_tab_state_mut().viewport.left_column =
                                    new_left.min(max_scroll);
                                view_state
                                    .buffer_tab_state_mut()
                                    .viewport
                                    .set_skip_ensure_visible();
                            }
                        }
                    } else {
                        // Jump drag (started from track) - jump to absolute position
                        let relative_col = col.saturating_sub(hscrollbar_rect.x) as f64;
                        let ratio = (relative_col / (track_width - 1.0)).clamp(0.0, 1.0);

                        if let Some(view_state) = self
                            .active_window_mut()
                            .split_view_states_mut()
                            .get_mut(&dragging_split_id)
                        {
                            let max_scroll = max_content_width.saturating_sub(visible_width);
                            let target_col = (ratio * max_scroll as f64).round() as usize;
                            view_state.buffer_tab_state_mut().viewport.left_column =
                                target_col.min(max_scroll);
                            view_state
                                .buffer_tab_state_mut()
                                .viewport
                                .set_skip_ensure_visible();
                        }
                    }

                    return Ok(());
                }
            }
        }
        Ok(())
    }

    /// Handle text selection drag - extends selection from anchor to current position
    pub(crate) fn handle_text_selection_drag(
        &mut self,
        drag: SelectionDrag,
        col: u16,
        row: u16,
    ) -> AnyhowResult<()> {
        use crate::model::event::Event;
        use crate::primitives::word_navigation::{find_word_end, find_word_start};

        let split_id = drag.pane;
        let Some(anchor_position) = drag.anchor else {
            return Ok(());
        };

        // Where the pane is, and which buffer it shows. The scan this replaces
        // read both from the painter's record of the last frame.
        let Some(content_rect) = self.pane_content_rect(split_id) else {
            return Ok(());
        };
        let Some(buffer_id) = self
            .windows
            .get(&self.active_window)
            .and_then(|w| w.pane_buffer(split_id))
        else {
            return Ok(());
        };

        let leaf_id = split_id;

        // A text row on the screen's own edge — the menu, tab or status bar
        // hidden — has nothing past it for the pointer to reach, so it is
        // where a drag past that edge happens: it counts as one row beyond
        // the text area (#3006) rather than as a row inside it, where the
        // view holds still (#3329).
        let edge_rows: isize = if row == 0 && row == content_rect.y {
            -1
        } else if row == self.terminal_height.saturating_sub(1)
            && row == content_rect.bottom().saturating_sub(1)
        {
            1
        } else {
            0
        };

        // Get fallback from SplitViewState viewport
        let fallback = self
            .active_window()
            .split_view_states()
            .get(&leaf_id)
            .map(|vs| vs.buffer_tab_state().viewport.top_byte())
            .unwrap_or(0);

        // Get compose width for this split
        let compose_width = self
            .active_window()
            .split_view_states()
            .get(&leaf_id)
            .and_then(|vs| vs.buffer_tab_state().compose_width);
        let view_mode = self
            .active_window()
            .split_view_states()
            .get(&leaf_id)
            .map(|vs| vs.buffer_tab_state().view_mode.clone())
            .unwrap_or_default();

        // Calculate the target position and selection geometry by
        // reading buffer state directly, then dispatch the move via
        // Window helpers.

        // Terminal scrollback views are unwrapped and gutter-free, so a
        // screen cell maps to a byte exactly (viewport top line + row).
        // Resolve directly instead of through the render-cached view-line
        // mappings: drag events processed after the live-grid→scrollback
        // flip but before the next render would otherwise resolve against
        // mappings cached from a *previous* buffer view of this split and
        // land the selection head far from the pointer.
        let terminal_grid_target = if self.active_window().is_terminal_buffer(buffer_id)
            && self
                .active_window()
                .split_terminal_scrollback(leaf_id, buffer_id)
        {
            self.terminal_grid_byte_at(leaf_id, buffer_id, content_rect, col, row)
        } else {
            None
        };

        // The rows the pane's last text pass drew, as its leaf keeps them —
        // borrowed for the resolve below, never copied: a drag samples this
        // on every motion report.
        let pane_gutter_width = self.pane_gutter_width(split_id, buffer_id);
        let view = self.active_window().pane_view(split_id);
        let cached_mappings: Option<&[crate::app::types::ViewLineMapping]> =
            view.as_deref().map(|v| &v.rows[..]);
        let Some((target_position, new_position, anchor_position, new_sticky_column)) = self
            .active_window()
            .buffers
            .get(&buffer_id)
            .and_then(|state| {
                let gutter_width = pane_gutter_width;
                let target_position = match terminal_grid_target {
                    Some(pos) => pos,
                    None => {
                        let target =
                            crate::app::click_geometry::screen_to_buffer_position_with_overshoot(
                                col,
                                row,
                                content_rect,
                                gutter_width,
                                cached_mappings,
                                fallback,
                                true, // Allow gutter clicks for drag selection
                                compose_width,
                                &view_mode,
                            )?;
                        // Pointer outside the text area: the row→line lookup
                        // can only name lines that are on screen, so it clamps
                        // to the first/last visible one and the selection head
                        // stops dead at the viewport edge. Carry the rows past
                        // the edge into lines past the edge, so the head keeps
                        // moving and the viewport follows it (issue #3006).
                        //
                        // Without this the drag only ever scrolls as a side
                        // effect of the scroll-off margin, so a configured
                        // `scroll_offset = 0` means dragging past the edge
                        // does nothing at all.
                        let rows_past_edge = target.row_overshoot as isize
                            - target.row_undershoot as isize
                            + edge_rows;
                        crate::app::click_geometry::position_offset_by_lines(
                            &state.buffer,
                            target.position,
                            rows_past_edge,
                        )
                    }
                };
                // After a double click the drag extends by whole words, and
                // going backwards it keeps the clicked word by anchoring at
                // its end.
                let (new_position, anchor_pos) = match drag.word_end {
                    Some(_) if target_position >= anchor_position => (
                        find_word_end(&state.buffer, target_position),
                        anchor_position,
                    ),
                    Some(word_end) => (find_word_start(&state.buffer, target_position), word_end),
                    None => (target_position, anchor_position),
                };
                // The column the head's row draws it at, as a click sets it
                // (tabs at the buffer's tab stops, counted from the start of
                // a wrapped row); a head off screen has no drawn row, and
                // falls back to the line's character widths.
                // The dragged-to text column, which is what keeps the caret on
                // the row dragged over when the head lands on the end of a row
                // a wrap broke inside a run: that byte is the row below's
                // first character, so `byte_to_visual_column` reads as that
                // row's column 0 and the caret jumped a row while the
                // selection still ended at this row's right edge. A click at
                // the same cell takes the clicked column for the same reason
                // (see `click_handlers`); soft wrap rules out a horizontal
                // scroll, so the screen column is the text column.
                let dragged_text_col =
                    (col as usize).saturating_sub(content_rect.x as usize + gutter_width as usize);
                let drag_column_claims_row_end = view.as_deref().is_some_and(|v| {
                    v.rows.iter().any(|r| {
                        r.claims_contested_end(
                            new_position,
                            Some(GoalColumn::walked(dragged_text_col)),
                        )
                    })
                });
                let new_sticky_column = if drag_column_claims_row_end {
                    Some(GoalColumn::walked(dragged_text_col))
                } else {
                    view.as_deref()
                        .and_then(|v| v.byte_to_visual_column(new_position))
                        .or_else(|| {
                            crate::primitives::display_width::visual_column_of(
                                &state.buffer,
                                new_position,
                            )
                        })
                        .map(GoalColumn::walked)
                };
                Some((target_position, new_position, anchor_pos, new_sticky_column))
            })
        else {
            return Ok(());
        };
        drop(view);
        let _ = target_position;

        let (primary_cursor_id, old_position, old_anchor, old_sticky_column) = self
            .active_window()
            .buffers
            .splits()
            .and_then(|(_, vs)| vs.get(&leaf_id))
            .map(|vs| {
                let cursor = vs.buffer_tab_state().cursors.primary();
                (
                    vs.buffer_tab_state().cursors.primary_id(),
                    cursor.position,
                    cursor.anchor,
                    cursor.sticky_column,
                )
            })
            .unwrap_or((CursorId(0), 0, None, None));

        let event = Event::MoveCursor {
            cursor_id: primary_cursor_id,
            old_position,
            new_position,
            old_anchor,
            new_anchor: Some(anchor_position),
            old_sticky_column,
            new_sticky_column: new_sticky_column.or(old_sticky_column),
        };

        if let Some(event_log) = self.active_window_mut().event_logs.get_mut(&buffer_id) {
            event_log.append(event.clone());
        }
        // Above or below the text rows, a drag is cursor motion that owns
        // vertical placement — exactly like a key press, which clears this
        // same flag in `handle_key`. A wheel or scrollbar scroll sets
        // `skip_ensure_visible` so the render pass won't yank the viewport
        // back to the cursor, and nothing on the mouse path used to clear it
        // again: after any scroll by wheel or scrollbar, a drag-select moved
        // the selection head but the viewport stayed frozen, in *both*
        // directions (issue #3006).
        //
        // Level with the text rows the head is on the pointer's row, which is
        // on screen by construction, so the rows must stay put — whether the
        // pointer is over the text or has left the pane sideways. Letting
        // ensure-visible place them applied the scroll-off margin to the
        // head: a drag within `scroll_offset` rows of an edge scrolled the
        // view, the next motion at the same screen row then named a line
        // further along, and the selection ran away from the pointer —
        // backwards from the anchor on a drag along the top rows (issue
        // #3329). The columns still follow the head: with no wrap its cell
        // can be the gutter's (the line's first visible column) or the last
        // one, and scrolling sideways from there is how a drag reaches the
        // rest of a long line.
        let pointer_level_with_text =
            (content_rect.y..content_rect.bottom()).contains(&row) && edge_rows == 0;
        if let Some(view_state) = self
            .windows
            .get_mut(&self.active_window)
            .and_then(|w| w.buffers.split_view_states_mut())
            .and_then(|states| states.get_mut(&leaf_id))
        {
            if pointer_level_with_text {
                view_state
                    .buffer_tab_state_mut()
                    .viewport
                    .hold_rows_while_head_at(new_position);
            } else {
                view_state
                    .buffer_tab_state_mut()
                    .viewport
                    .clear_skip_ensure_visible();
            }
        }
        self.active_window_mut()
            .apply_event_to_buffer(buffer_id, leaf_id, &event);

        Ok(())
    }

    /// Handle separator drag for split resizing
    pub(crate) fn handle_separator_drag(
        &mut self,
        col: u16,
        row: u16,
        drag: crate::app::types::SeparatorDrag,
    ) -> AnyhowResult<()> {
        let crate::app::types::SeparatorDrag {
            container: split_id,
            direction,
            press: (start_col, start_row),
            start_ratio,
        } = drag;
        let Some(editor_area) = self.body_area() else {
            return Ok(());
        };

        // Calculate the delta in screen space
        let (delta, total_size) = match direction {
            SplitDirection::Horizontal => {
                // For horizontal splits, we move the separator up/down (row changes)
                let delta = row as i32 - start_row as i32;
                let total = editor_area.height as i32;
                (delta, total)
            }
            SplitDirection::Vertical => {
                // For vertical splits, we move the separator left/right (col changes)
                let delta = col as i32 - start_col as i32;
                // Mirrored UI: the first pane is the right one.
                let delta = if fresh_core::bidi::ui_rtl() {
                    -delta
                } else {
                    delta
                };
                let total = editor_area.width as i32;
                (delta, total)
            }
        };

        // Convert screen delta to ratio delta
        // The ratio represents the fraction of space the first split gets
        if total_size > 0 {
            let ratio_delta = delta as f32 / total_size as f32;
            // Store the raw fraction; the absolute minimum-pane-size guard is
            // enforced at layout time, so dragging the separator toward the
            // edge stops when the sibling would drop below the minimum size
            // rather than at a fixed 10%/90%.
            let new_ratio = (start_ratio + ratio_delta).clamp(0.0, 1.0);

            // Update the split ratio. The container may live in the main
            // split tree or inside a stashed Grouped subtree (buffer group
            // panels like the theme editor); try the main tree first and
            // fall back to the grouped subtrees.
            let main_ratio = self
                .active_window()
                .split_manager()
                .get_ratio(split_id.into());
            // **A ratio that did not move does not reflow.** The grip holds
            // the pointer capture for the whole drag, so its `Move` fires for
            // every motion report — including the ones that travel *along*
            // the divider rather than across it, where `delta` is unchanged
            // and this recomputes the ratio it already has. `relayout` is a
            // full geometry pass (every window's panes placed, every visible
            // PTY resized) and it was being paid for each of those.
            let current = main_ratio.or_else(|| {
                self.windows
                    .get(&self.active_window)
                    .and_then(|w| w.grouped_split_ratio(split_id))
            });
            if current == Some(new_ratio) {
                return Ok(());
            }
            if main_ratio.is_some() {
                // Guarded by the `get_ratio(..).is_some()` check above, so
                // this id resolves to a resizable Split; the bool result is
                // not actionable here (the drag can only target a container).
                let _resized = self
                    .active_window_mut()
                    .split_manager_mut()
                    .set_ratio(split_id, new_ratio);
            } else {
                self.set_grouped_split_ratio(split_id, new_ratio);
            }
            // Reflow live as the separator moves so terminals track the
            // split sizes during the drag, not just on release.
            self.relayout();
        }

        Ok(())
    }
}
