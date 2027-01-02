//! Composite buffer management actions
//!
//! This module handles creating, managing, and closing composite buffers
//! which display multiple source buffers in a single tab. What a composite
//! view does with a key, a click or a jump is `composite_nav`'s, which the
//! workspace server runs too for a client that draws composites itself;
//! here it is applied to this window's composites, their sources the
//! window's buffers.

use crate::app::composite_nav::{self, CompositeSize, Handled, COMPOSITE_HEADER_HEIGHT};
use crate::app::types::BufferMetadata;
use crate::app::Editor;
use crate::model::composite_buffer::{CompositeBuffer, CompositeLayout, LineAlignment, SourcePane};
use crate::model::event::{BufferId, LeafId};
use crate::view::composite_view::CompositeViewState;
use anyhow::Result as AnyhowResult;

impl crate::app::window::Window {
    /// Check if a buffer is a composite buffer
    pub fn is_composite_buffer(&self, buffer_id: BufferId) -> bool {
        self.composite_buffers.contains_key(&buffer_id)
    }

    /// Get a composite buffer by ID
    pub fn get_composite(&self, buffer_id: BufferId) -> Option<&CompositeBuffer> {
        self.composite_buffers.get(&buffer_id)
    }

    /// Get a mutable composite buffer by ID
    pub fn get_composite_mut(&mut self, buffer_id: BufferId) -> Option<&mut CompositeBuffer> {
        self.composite_buffers.get_mut(&buffer_id)
    }

    /// Cursor info for the active composite (diff-view) buffer.
    ///
    /// Returns `None` when the active buffer is not a composite buffer.
    /// Otherwise yields `(focused_pane, pane_count, per_pane_source_line)`
    /// where each entry of `per_pane_source_line` is the 0-indexed source
    /// line shown in that pane on the cursor's aligned row (`None` where the
    /// pane has no content on that row — e.g. the blank side of an insertion
    /// or deletion). Plugins use this to map a side-by-side cursor back to a
    /// concrete (file version, line) so they can open it on disk.
    ///
    /// The cursor can rest on a hunk-header / spacer alignment row that has no
    /// source content on any pane (e.g. at the very top of the diff, before
    /// the first context line). From such a row "open the file" should still
    /// target a real line, so the cursor row is first resolved to the nearest
    /// row that carries content — scanning down (into the hunk the header
    /// introduces) before up. Rows that already have content on at least one
    /// pane are used as-is, preserving per-pane `None` for the blank side of
    /// an add/delete.
    pub fn active_composite_cursor_info(&self) -> Option<(usize, usize, Vec<Option<usize>>)> {
        let (split_id, buffer_id) = self.effective_active_pair();
        let composite = self.composite_buffers.get(&buffer_id)?;
        let view_state = self.composite_view_states.get(&(split_id, buffer_id))?;
        Some(composite_nav::cursor_info(composite, view_state))
    }

    /// Set the line alignment for a composite buffer
    pub fn set_composite_alignment(&mut self, buffer_id: BufferId, alignment: LineAlignment) {
        if let Some(composite) = self.composite_buffers.get_mut(&buffer_id) {
            composite.set_alignment(alignment);
        }
    }

    /// Close a composite buffer and clean up associated state
    pub fn close_composite_buffer(&mut self, buffer_id: BufferId) {
        self.composite_buffers.remove(&buffer_id);
        self.buffer_metadata.remove(&buffer_id);
        self.composite_view_states
            .retain(|(_, bid), _| *bid != buffer_id);
    }

    /// Switch focus to the next pane in a composite buffer
    pub fn composite_focus_next(&mut self, split_id: LeafId, buffer_id: BufferId) {
        if let Some(composite) = self.composite_buffers.get_mut(&buffer_id) {
            composite.focus_next();
        }
        if let Some(view_state) = self.composite_view_states.get_mut(&(split_id, buffer_id)) {
            view_state.focus_next_pane();
        }
    }

    /// Switch focus to the previous pane in a composite buffer
    pub fn composite_focus_prev(&mut self, split_id: LeafId, buffer_id: BufferId) {
        if let Some(composite) = self.composite_buffers.get_mut(&buffer_id) {
            composite.focus_prev();
        }
        if let Some(view_state) = self.composite_view_states.get_mut(&(split_id, buffer_id)) {
            view_state.focus_prev_pane();
        }
    }

    /// Effective viewport height for composite-buffer scrolling on
    /// `split_id`. Subtracts the one-row composite header from the
    /// raw split viewport. Falls back to a 24-row default when the
    /// split doesn't yet have a viewport (pre-first-render).
    fn get_composite_viewport_height(&self, split_id: LeafId) -> usize {
        const COMPOSITE_HEADER_HEIGHT: u16 = 1;
        const DEFAULT_VIEWPORT_HEIGHT: usize = 24;

        self.buffers
            .splits()
            .map(|(_, vs)| vs)
            .expect("window must have a populated split layout")
            .get(&split_id)
            .map(|vs| {
                vs.buffer_tab_state()
                    .viewport
                    .height
                    .saturating_sub(COMPOSITE_HEADER_HEIGHT) as usize
            })
            .unwrap_or(DEFAULT_VIEWPORT_HEIGHT)
    }

    /// The 0-indexed source line a composite (diff) view's cursor is on in
    /// its focused pane, or `None` when `buffer_id` has no composite view in
    /// `split_id`. A row with no line in the focused pane (padding opposite
    /// an insertion) reports its alignment row.
    pub(crate) fn composite_cursor_line(
        &self,
        split_id: LeafId,
        buffer_id: BufferId,
    ) -> Option<usize> {
        let vs = self.composite_view_states.get(&(split_id, buffer_id))?;
        let composite = self.composite_buffers.get(&buffer_id)?;
        Some(
            composite
                .alignment
                .get_row(vs.cursor_row)
                .and_then(|row| row.get_pane_line(vs.focused_pane))
                .map_or(vs.cursor_row, |line_ref| line_ref.line),
        )
    }

    /// The 0-indexed line of the primary cursor of `buffer_id` in `split_id`:
    /// the one statement of what the status bar's `Ln`, Goto Line's relative
    /// targets and a plugin's `getCursorLine()` report.
    ///
    /// Derived from the cursor on every call. It used to be a per-buffer
    /// cache that every cursor placement had to refresh; the ones that did
    /// not — a restore, a jump, a file shown in a second window — left the
    /// status bar on the wrong line (#2301, #3167, #3397). A cache per
    /// buffer could not be right anyway once two windows show the same file
    /// with their cursors in different places.
    pub(crate) fn primary_cursor_line(&self, split_id: LeafId, buffer_id: BufferId) -> usize {
        if let Some(line) = self.composite_cursor_line(split_id, buffer_id) {
            return line;
        }
        let Some(state) = self.buffers.get(&buffer_id) else {
            return 0;
        };
        let position = self
            .split_view_states()
            .get(&split_id)
            .map_or(0, |vs| vs.buffer_tab_state().cursors.primary().position);
        state.line_of_position(position)
    }

    /// Mirror the composite view's cursor row/column back onto the
    /// active split's view state. Called from hunk-navigation handlers so
    /// the status-bar `Col` reflects the new alignment row instead of stale
    /// pre-jump data; its `Ln` is derived from the composite view state
    /// itself (see [`Self::composite_cursor_line`]).
    fn sync_editor_cursor_from_composite(&mut self, split_id: LeafId, buffer_id: BufferId) {
        let cursor_column = self
            .composite_view_states
            .get(&(split_id, buffer_id))
            .map_or(0, |vs| vs.cursor_column);

        // Write the cursor column into the same leaf the composite is keyed
        // under (`split_id`), not a recomputed `active_split()` — for the
        // Review Diff group tab those differ and the status-bar column would
        // land on the wrong leaf's view state.
        if let Some((_, vs_map)) = self.buffers.splits_mut() {
            if let Some(view_state) = vs_map.get_mut(&split_id) {
                view_state
                    .buffer_tab_state_mut()
                    .cursors
                    .primary_mut()
                    .position = cursor_column;
            }
        }
    }

    /// Navigate to the next hunk (composite-buffer diff view) on
    /// `split_id`. Centers the new hunk header roughly a third of the
    /// way down the viewport and syncs the editor cursor so the status
    /// bar's Ln/Col follows. Returns `true` iff a next hunk existed.
    pub fn composite_next_hunk(&mut self, split_id: LeafId, buffer_id: BufferId) -> bool {
        self.composite_jump_hunk(split_id, buffer_id, true)
    }

    /// Navigate to the previous hunk in a composite-buffer diff view.
    /// See `composite_next_hunk` for behaviour.
    pub fn composite_prev_hunk(&mut self, split_id: LeafId, buffer_id: BufferId) -> bool {
        self.composite_jump_hunk(split_id, buffer_id, false)
    }

    /// The next hunk (`forward`) or the previous one, framed; the editor
    /// cursor synced when the view moved.
    fn composite_jump_hunk(
        &mut self,
        split_id: LeafId,
        buffer_id: BufferId,
        forward: bool,
    ) -> bool {
        let viewport_height = self.get_composite_viewport_height(split_id);
        let moved = match (
            self.composite_buffers.get(&buffer_id),
            self.composite_view_states.get_mut(&(split_id, buffer_id)),
        ) {
            (Some(composite), Some(view_state)) => {
                composite_nav::jump_hunk(composite, view_state, forward, viewport_height)
            }
            _ => false,
        };
        if moved {
            self.sync_editor_cursor_from_composite(split_id, buffer_id);
        }
        moved
    }

    /// Hunk navigation entry point that resolves `split_id` from this
    /// window's active split. Used by keybinding handlers that don't
    /// carry a split id.
    pub fn composite_next_hunk_active(&mut self, buffer_id: BufferId) -> bool {
        // Inner group leaf (see `handle_composite_action`): the composite
        // lives in the focused group leaf, not the outer active split.
        let split_id = self.effective_active_pair().0;
        self.composite_next_hunk(split_id, buffer_id)
    }

    /// `composite_prev_hunk` flavour for the active split.
    pub fn composite_prev_hunk_active(&mut self, buffer_id: BufferId) -> bool {
        let split_id = self.effective_active_pair().0;
        self.composite_prev_hunk(split_id, buffer_id)
    }

    /// Scroll a composite-buffer view by `delta` rows, clamped to the
    /// composite's row count. No-op if the buffer or view state is
    /// missing.
    pub fn composite_scroll(&mut self, split_id: LeafId, buffer_id: BufferId, delta: isize) {
        if let (Some(composite), Some(view_state)) = (
            self.composite_buffers.get(&buffer_id),
            self.composite_view_states.get_mut(&(split_id, buffer_id)),
        ) {
            composite_nav::scroll(composite, view_state, delta);
        }
    }

    /// Put the composite's cursor on the aligned row that shows source
    /// line `line` (0-indexed) of pane `pane`, scrolled a third of the way
    /// down the viewport — the same framing `composite_next_hunk` uses.
    ///
    /// This is how a caller holding a concrete file line (a review comment,
    /// or the line the unified stream was sitting on before the layout
    /// flipped) lands the side-by-side view on that exact line, rather than
    /// on the top of the enclosing hunk. Returns `true` if the line is
    /// present in that pane.
    pub fn composite_cursor_to_source_line(
        &mut self,
        split_id: LeafId,
        buffer_id: BufferId,
        pane: usize,
        line: usize,
    ) -> bool {
        let viewport_height = self.get_composite_viewport_height(split_id);
        let Some(composite) = self.composite_buffers.get_mut(&buffer_id) else {
            return false;
        };
        let pane_count = composite.pane_count();
        if composite_nav::row_of_source_line(composite, pane, line).is_none() {
            return false;
        }
        // The view state is normally created by the first render of the
        // composite. A caller placing the cursor right after building one
        // (a layout flip) gets here first, so create it rather than
        // dropping the request — `flush_layout` only reaches composites in
        // the main split tree, not those inside a buffer group.
        let view_state = self
            .composite_view_states
            .entry((split_id, buffer_id))
            .or_insert_with(|| CompositeViewState::new(buffer_id, pane_count));
        composite_nav::cursor_to_source_line(composite, view_state, pane, line, viewport_height);
        self.sync_editor_cursor_from_composite(split_id, buffer_id);
        true
    }
}

/// Fields of a `PluginCommand::CreateCompositeBuffer`, grouped so
/// [`Editor::handle_create_composite_buffer`] takes one argument.
#[cfg(feature = "plugins")]
pub(crate) struct CreateCompositeBufferArgs {
    pub name: String,
    pub mode: String,
    pub layout_config: fresh_core::api::CompositeLayoutConfig,
    pub source_configs: Vec<fresh_core::api::CompositeSourceConfig>,
    pub hunks: Option<Vec<fresh_core::api::CompositeHunk>>,
    pub initial_focus_hunk: Option<usize>,
    pub request_id: Option<u64>,
}

impl Editor {
    // =========================================================================
    // Layout Flush (synchronous state materialization)
    // =========================================================================

    /// Force-materialize render-dependent state for all visible splits.
    ///
    /// This is the editor's equivalent of iOS `layoutIfNeeded()` or browser
    /// forced reflow. It ensures that `CompositeViewState` entries exist for
    /// any visible composite buffer, using the split's current viewport
    /// dimensions. After calling this, commands like `compositeNextHunk` can
    /// safely read and modify view state that would otherwise only exist after
    /// the next render cycle.
    pub fn flush_layout(&mut self) {
        use crate::view::composite_view::CompositeViewState;

        // Which leaves, not where. This used to ask the split manager for
        // rectangles in a box it made up — the whole terminal, which is not
        // the box the grid is laid out in — and then dropped them.
        let visible = self.active_window().split_manager().visible_leaves();

        for (split_id, buffer_id) in &visible {
            // Only process composite buffers
            if let Some(composite) = self.active_window().composite_buffers.get(buffer_id) {
                let pane_count = composite.pane_count();
                self.active_window_mut()
                    .composite_view_states
                    .entry((*split_id, *buffer_id))
                    .or_insert_with(|| CompositeViewState::new(*buffer_id, pane_count));
            }
        }
    }

    // =========================================================================
    // Composite Buffer Methods
    // =========================================================================
    //
    // The simple read/write helpers (`is_composite_buffer`, `get_composite`,
    // `get_composite_mut`, `set_composite_alignment`, `close_composite_buffer`,
    // `composite_focus_next`, `composite_focus_prev`) live on `impl Window`
    // above — call them via `self.active_window().X` /
    // `self.active_window_mut().X` from `impl Editor`. The remaining
    // methods below stay on `impl Editor` because they read editor-global
    // state (`terminal_width`/`height`, plugin manager, status messages)
    // alongside their window-scoped work.

    /// Create a new composite buffer
    ///
    /// # Arguments
    /// * `name` - Display name for the composite buffer (shown in tab)
    /// * `mode` - Mode for keybindings (e.g., "diff-view")
    /// * `layout` - How panes are arranged (side-by-side, stacked, unified)
    /// * `sources` - Source panes to display
    ///
    /// # Returns
    /// The ID of the newly created composite buffer
    pub fn create_composite_buffer(
        &mut self,
        name: String,
        mode: String,
        layout: CompositeLayout,
        sources: Vec<SourcePane>,
    ) -> BufferId {
        let buffer_id = self.alloc_buffer_id();
        self.insert_composite_buffer(CompositeBuffer::new(buffer_id, name, mode, layout, sources));
        buffer_id
    }

    /// Composite `composite` made one of the active window's buffers, under
    /// its own id: shown in tabs and by `showBuffer`, drawn by the
    /// composite renderer.
    fn insert_composite_buffer(&mut self, composite: CompositeBuffer) {
        let buffer_id = composite.id;
        let name = composite.name.clone();
        let mode = composite.mode.clone();
        self.active_window_mut()
            .composite_buffers
            .insert(buffer_id, composite);

        // Add metadata for display
        // Note: We use virtual_buffer() but override hidden_from_tabs since composite buffers
        // should be visible in tabs (unlike their hidden source panes)
        let mut metadata = BufferMetadata::virtual_buffer(name.clone(), mode.clone(), true);
        metadata.hidden_from_tabs = false;
        self.active_window_mut()
            .buffer_metadata
            .insert(buffer_id, metadata);

        // Create an EditorState entry so the buffer can be shown in tabs and via showBuffer()
        // The actual content rendering is handled by the composite renderer
        let mut state = crate::state::EditorState::new(
            80,
            24,
            self.config.editor.large_file_threshold_bytes as usize,
            std::sync::Arc::clone(&self.authority().filesystem),
        );
        state.is_composite_buffer = true;
        state.editing_disabled = true;
        state.mode = mode;
        self.windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .insert(buffer_id, state, crate::app::window::Backing::NoFile);
        // Create an event log entry (required for many editor operations)
        self.active_window_mut()
            .event_logs
            .insert(buffer_id, crate::model::event::EventLog::new());

        // NOTE: the composite is intentionally NOT auto-attached to the
        // active split here. Callers place it explicitly — `showBuffer` for a
        // standalone drill-down (which adds it to the active split via
        // `set_active_buffer`), or `setBufferGroupPanelBuffer` for an in-panel
        // review center. Attaching here too left the composite as a stray tab
        // in the main split, spawning "[No Name]" tabs when it was later
        // closed on a file switch.
    }

    // `set_composite_alignment`, `close_composite_buffer`,
    // `composite_focus_next`, `composite_focus_prev` moved to
    // `impl Window` above. Editor callers reach them via
    // `self.active_window_mut().X(...)`.

    // =========================================================================
    // Action Handling for Composite Buffers
    // =========================================================================

    /// Handle an action for a composite buffer.
    ///
    /// For navigation and selection actions, this forwards to the focused source buffer
    /// and syncs scroll between panes. Returns Some(true) if handled, None to fall through
    /// to normal buffer handling.
    pub fn handle_composite_action(
        &mut self,
        buffer_id: BufferId,
        action: &crate::input::keybindings::Action,
    ) -> Option<bool> {
        // Resolve the leaf the composite actually lives in. The Review Diff
        // panels are a group tab, so the focused composite is in an *inner*
        // group leaf, not the outer `active_split()`. `effective_active_pair`
        // descends into the focused group leaf (and matches how the renderer
        // keys `composite_view_states`), so the lookups below hit. Using the
        // outer `active_split()` here made every keyboard movement a no-op.
        let split_id = self.active_window().effective_active_pair().0;
        let arrow_key = self.bidi_arrow_key;
        let size = CompositeSize {
            viewport_height: self.active_window().get_composite_viewport_height(split_id),
            width: self.pane_content_rect(split_id).map(|rect| rect.width),
        };
        let win = self.active_window_mut();
        let composite = win.composite_buffers.get_mut(&buffer_id)?;
        let view_state = win.composite_view_states.get_mut(&(split_id, buffer_id))?;
        let sources: Vec<BufferId> = composite.sources.iter().map(|s| s.buffer_id).collect();
        let buffers = &win.buffers;
        let lines = |pane: usize, line: usize| -> Option<Vec<u8>> {
            buffers.get(sources.get(pane)?)?.buffer.get_line(line)
        };
        let directions = pane_directions(buffers, &sources);
        let handled = composite_nav::apply_action(
            composite,
            view_state,
            action,
            &lines,
            &directions,
            size,
            arrow_key,
        )?;
        match handled {
            // Don't clear selection after copy - user may want to continue
            // working with it
            Handled::Copied(text) => {
                if let Some(text) = text {
                    self.clipboard.copy(text);
                }
            }
            Handled::Moved => self
                .active_window_mut()
                .sync_editor_cursor_from_composite(split_id, buffer_id),
        }
        Some(true)
    }

    // =========================================================================
    // Plugin Command Handlers
    // =========================================================================

    /// Handle the CreateCompositeBuffer plugin command
    #[cfg(feature = "plugins")]
    pub(crate) fn handle_create_composite_buffer(&mut self, args: CreateCompositeBufferArgs) {
        let CreateCompositeBufferArgs {
            name,
            mode,
            layout_config,
            source_configs,
            hunks,
            initial_focus_hunk,
            request_id,
        } = args;
        let opts = fresh_core::api::CreateCompositeBufferOptions {
            name,
            mode,
            layout: layout_config,
            sources: source_configs,
            hunks,
            initial_focus_hunk,
        };
        // Line counts from source buffers
        let line_counts: Vec<usize> = opts
            .sources
            .iter()
            .map(|s| {
                self.buffers()
                    .get(&BufferId(s.buffer_id))
                    .and_then(|state| state.buffer.line_count())
                    .unwrap_or(0)
            })
            .collect();
        let buffer_id = self.alloc_buffer_id();
        let composite = composite_nav::composite_from_options(buffer_id, &opts, &line_counts);
        self.insert_composite_buffer(composite);

        tracing::info!(
            "Created composite buffer '{}' with mode '{}' (id={:?})",
            opts.name,
            opts.mode,
            buffer_id
        );

        // Resolve callback with buffer_id if request_id is provided
        if let Some(req_id) = request_id {
            // Return just the buffer ID as a number (consistent with createVirtualBuffer)
            let result = buffer_id.0.to_string();
            self.plugin_manager
                .read()
                .unwrap()
                .resolve_callback(fresh_core::api::JsCallbackId::from(req_id), result);
        }
    }

    /// Handle the UpdateCompositeAlignment plugin command
    #[cfg(feature = "plugins")]
    pub(crate) fn handle_update_composite_alignment(
        &mut self,
        buffer_id: BufferId,
        hunk_configs: Vec<fresh_core::api::CompositeHunk>,
    ) {
        let Some(composite) = self.active_window().composite_buffers.get(&buffer_id) else {
            return;
        };
        // Line counts from source buffers
        let line_counts: Vec<usize> = composite
            .sources
            .iter()
            .map(|s| {
                self.buffers()
                    .get(&s.buffer_id)
                    .and_then(|state| state.buffer.line_count())
                    .unwrap_or(0)
            })
            .collect();
        let alignment = composite_nav::alignment_of(&hunk_configs, &line_counts);
        self.active_window_mut()
            .set_composite_alignment(buffer_id, alignment);
    }

    /// Handle a mouse click in a composite buffer view
    pub(crate) fn handle_composite_click(
        &mut self,
        col: u16,
        row: u16,
        split_id: LeafId,
        buffer_id: BufferId,
        content_rect: ratatui::layout::Rect,
    ) -> AnyhowResult<()> {
        let x = col.saturating_sub(content_rect.x);
        // Below the header row ("OLD (HEAD)" / "NEW (Working)").
        let content_row = row
            .saturating_sub(content_rect.y)
            .saturating_sub(COMPOSITE_HEADER_HEIGHT) as usize;
        let win = self.active_window_mut();
        if let (Some(composite), Some(view_state)) = (
            win.composite_buffers.get_mut(&buffer_id),
            win.composite_view_states.get_mut(&(split_id, buffer_id)),
        ) {
            let sources: Vec<BufferId> = composite.sources.iter().map(|s| s.buffer_id).collect();
            let buffers = &win.buffers;
            let lines = |pane: usize, line: usize| -> Option<Vec<u8>> {
                buffers.get(sources.get(pane)?)?.buffer.get_line(line)
            };
            let directions = pane_directions(buffers, &sources);
            composite_nav::click(
                composite,
                view_state,
                x,
                content_row,
                content_rect.width,
                &lines,
                &directions,
            );
        }

        // A composite view has no buffer selection for a drag to extend.
        self.active_window_mut().mouse_state.drag = None;

        // Sync cursor position to EditorState for status bar display
        self.active_window_mut()
            .sync_editor_cursor_from_composite(split_id, buffer_id);

        Ok(())
    }
}

/// Each pane's file's paragraph direction (bidi), by pane.
fn pane_directions(
    buffers: &crate::app::window::buffers::WindowBuffers,
    sources: &[BufferId],
) -> Vec<fresh_core::bidi::ParagraphMode> {
    sources
        .iter()
        .map(|id| {
            buffers
                .get(id)
                .map(|state| state.buffer_settings.paragraph_direction)
                .unwrap_or_default()
        })
        .collect()
}
