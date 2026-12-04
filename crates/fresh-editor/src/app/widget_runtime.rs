//! Shared widget / floating-panel runtime methods on `Editor`.
//!
//! This module holds the editor-side widget runtime that backs both the
//! plugin widget API and the built-in UI. It is intentionally NOT gated
//! behind the `plugins` feature: these methods are invoked from non-plugin
//! input/mouse/lifecycle code and must compile in plugin-less builds.
//!
//! The plugin-only command dispatch (`handle_plugin_command` and the
//! per-command handlers reachable only from it) lives in the
//! `plugins`-gated `plugin_dispatch` / `plugin_commands` modules.

use super::panel_host::PanelHost as _;
use super::tree_move_preview::TreeMovePreviews as _;
use crate::model::event::{BufferId, LeafId, SplitId};

use super::Editor;

/// Translate the plugin-facing animation description to the internal
/// `AnimationKind` the runner consumes.
pub(super) fn translate_plugin_animation_kind(
    kind: fresh_core::api::PluginAnimationKind,
) -> crate::view::animation::AnimationKind {
    use crate::view::animation::{AnimationKind, Edge};
    use fresh_core::api::{PluginAnimationEdge, PluginAnimationKind};
    use std::time::Duration;
    match kind {
        PluginAnimationKind::SlideIn {
            from,
            duration_ms,
            delay_ms,
        } => AnimationKind::SlideIn {
            from: match from {
                PluginAnimationEdge::Top => Edge::Top,
                PluginAnimationEdge::Bottom => Edge::Bottom,
                PluginAnimationEdge::Left => Edge::Left,
                PluginAnimationEdge::Right => Edge::Right,
            },
            duration: Duration::from_millis(duration_ms as u64),
            delay: Duration::from_millis(delay_ms as u64),
        },
    }
}

impl Editor {
    /// Deliver a `widget_event` hook to the plugin owning `panel_key` —
    /// and to that plugin only. Panel ids are plugin-local, so the event
    /// carries the bare id; no other plugin ever sees it.
    pub(crate) fn fire_widget_event(
        &self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: String,
        event_type: String,
        payload: serde_json::Value,
    ) {
        if !self
            .plugin_manager
            .read()
            .unwrap()
            .has_subscribers("widget_event")
        {
            return;
        }
        self.publish_panel_focus();
        let focus_key = self
            .widget_registry
            .focus_key(panel_key)
            .map(str::to_string)
            .unwrap_or_default();
        self.plugin_manager.read().unwrap().run_hook_for_plugin(
            &panel_key.plugin,
            "widget_event",
            fresh_core::hooks::HookArgs::WidgetEvent {
                window_id: self.active_window.0,
                panel_id: panel_key.id,
                widget_key,
                event_type,
                payload,
                focus_key,
            },
        );
    }

    /// Publish every mounted panel's focus fact to the plugins' state
    /// snapshot, where `editor.getPanelFocusKey` reads it.
    ///
    /// Cheap and targeted rather than a full snapshot refresh, because it
    /// runs ahead of every `widget_event` and every plugin action: those are
    /// the moments plugin code runs in answer to the user, and what it reads
    /// about focus then must be what the host decided a moment ago.
    pub(crate) fn publish_panel_focus(&self) {
        #[cfg(feature = "plugins")]
        {
            let Some(handle) = self.plugin_manager.read().unwrap().state_snapshot_handle() else {
                return;
            };
            let Ok(mut snapshot) = handle.write() else {
                return;
            };
            snapshot.panel_focus.clear();
            for (key, focus) in self.widget_registry.focus_keys() {
                snapshot
                    .panel_focus
                    .entry(key.plugin.clone())
                    .or_default()
                    .insert(key.id, focus.to_string());
            }
        }
    }

    /// The described page in the pane that holds the keyboard, if there is
    /// one.
    pub(crate) fn active_page_panel(&self) -> Option<crate::widgets::PanelKey> {
        let buffer = self.active_buffer();
        self.widget_registry
            .panels_for_buffer(buffer)
            .into_iter()
            .find(|k| self.widget_registry.get(k).is_some_and(|p| p.page))
    }

    /// **The page follows the caret.** Run after every event that could have
    /// moved it — an arrow key, a page key, a click on the text, and equally
    /// an edit, which moves the caret without being a `MoveCursor`.
    ///
    /// This is the whole of a page's navigation, and it is why the page binds
    /// nothing. The mirror buffer under a described pane is a real buffer with
    /// a real cursor, so every motion the editor already has — the arrows,
    /// `Home`/`End`, `Ctrl+Home`/`Ctrl+End`, the page keys, word motions, vi
    /// operators, and whatever the user rebound them to — moves it for free.
    /// The page's job is to *read* where that caret ended up: bring its row
    /// into the window, draw the caret there, and point the keyboard at
    /// whatever control the row carries.
    ///
    /// The caret is read off the buffer rather than out of the event. Those
    /// differ — an edit has no new-position field at all, a `Batch` can nest
    /// another whose last move is the one that counts, and a position can be
    /// clamped on the way in — and every one of those differences was a hole
    /// while the page matched on key names instead.
    pub(super) fn page_follows_caret(&mut self) {
        let Some(key) = self.active_page_panel() else {
            return;
        };
        let follows = self
            .widget_registry
            .get(&key)
            .is_some_and(|p| p.focus_follows_cursor);
        let position = self.active_window().active_cursors().primary().position;
        let st = self.active_state();
        let row = st.buffer.get_line_number(position);
        // **A display column, not a byte one.** The page's spans come off the
        // laid-out tree, so the reader's column has to be in the same units
        // the tree is in — and the rows carrying controls are exactly the
        // rows drawn in box glyphs, where three bytes are one column. The
        // mirror is where the two meet, so the conversion belongs here and in
        // `mirror_page_reader_into_buffer`, which does it the other way.
        let col = st
            .buffer
            .line_start_offset(row)
            .map(|start| {
                display_col_of(
                    &Self::page_line(&st.buffer, row),
                    position.saturating_sub(start),
                )
            })
            .unwrap_or(0);
        let at = (row as u32, col);
        if self.page_reading.get(&key) == Some(&at) {
            return;
        }
        // **A page with no reader still follows one.** `focusFollowsCursor`
        // decides whether the caret is *drawn* and whether focus is seated on
        // its row; the window follows the caret either way, because a page
        // whose text scrolled away from the cursor it reports in the status
        // bar is a page that has lost its place.
        if follows {
            self.page_reading.insert(key.clone(), at);
        }
        if let Some(anchor) = self.page_anchors.get(&key) {
            anchor.reveal(at.0);
        }
        self.shell_description_stale = true;
        if follows {
            self.sync_widget_focus_to_reading_row(&key);
        }
    }

    /// An editor action a page answers for itself, applied to its window.
    ///
    /// **The page does not re-bind anything.** Its keys are the editor's —
    /// resolved once, by the one resolver, against the user's own keymap —
    /// and this is the short list of *actions* whose subject is the window
    /// rather than a buffer's cursor. Everything else the editor still does:
    /// a page mounted in a pane switches tabs, opens the palette and quits
    /// with the same keys as any other pane, because nothing here claims
    /// them.
    ///
    /// Returns whether the action was the page's.
    pub(crate) fn page_takes_action(&mut self, action: &crate::input::keybindings::Action) -> bool {
        use crate::input::keybindings::Action;
        // **A page key moves the window by a page too**, so the caret keeps
        // its place on screen — which is what paging *is* in every other
        // buffer, and the one thing a minimal reveal cannot do: revealed
        // alone, a caret a page further down lands on the window's last row,
        // and the page after that reads as one row of movement.
        //
        // The caret's own move stays the editor's, so a page key is not
        // consumed here: the window goes first and the action follows it.
        enum Step {
            Rows(i32),
            Pages(i32),
        }
        let (step, consumed) = match action {
            Action::ScrollUp => (Step::Rows(-1), true),
            Action::ScrollDown => (Step::Rows(1), true),
            Action::MovePageUp | Action::SelectPageUp => (Step::Pages(-1), false),
            Action::MovePageDown | Action::SelectPageDown => (Step::Pages(1), false),
            _ => return false,
        };
        let Some(key) = self.active_page_panel() else {
            return false;
        };
        let Some(anchor) = self.page_anchors.get(&key) else {
            return false;
        };
        match step {
            Step::Rows(n) => anchor.scroll_by(n),
            Step::Pages(n) => anchor.scroll_by_pages(n),
        }
        self.shell_description_stale = true;
        consumed
    }

    /// The column a composed buffer is painted into, or `None` when it is
    /// not composing.
    ///
    /// The narrow half of [`Self::widget_panel_width`]'s reading, on its own
    /// because a described panel needs the number the *pane* is flanked by
    /// rather than the number its rows are laid out to. Read from this
    /// buffer's state and not through the split's deref, for the reason
    /// argued there: `SplitViewState` answers for whichever buffer is active
    /// in the split, which is the neighbouring tab whenever this panel is
    /// behind one.
    pub(crate) fn buffer_compose_width(&self, buffer_id: BufferId) -> Option<u16> {
        self.windows
            .get(&self.active_window)
            .and_then(|w| w.buffers.splits())
            .map(|(_, vs)| vs)?
            .values()
            .find(|vs| {
                vs.buffer_state(buffer_id).is_some() && vs.buffer_tab_state().viewport.width > 0
            })
            .and_then(|vs| vs.buffer_state(buffer_id))
            .and_then(|b| b.compose_width)
    }

    /// Forget every panel mounted into `buffer_id`, because that buffer is
    /// being closed.
    ///
    /// **The registry is the editor's and the buffer is the window's, and
    /// nothing else joined those two lifetimes.** A panel whose buffer went
    /// away — the tab's `×`, `Ctrl+W`, closing the workspace's last file —
    /// stayed mounted, so every later sweep over the registry kept trying to
    /// paint it: a resize re-renders *all* of them, and each attempt wrote
    /// its rows into a buffer that no longer exists. That is the
    /// `rerender_widget_panel(welcome_screen:1) failed: Buffer not found`
    /// that appeared in the log on every terminal resize after the welcome
    /// page's tab was closed.
    ///
    /// The plugin learns of the close from the `buffer_closed` hook and drops
    /// its own handle; this is the host's half of the same teardown, and it
    /// mirrors what `handle_unmount_widget_panel` does when the plugin
    /// unmounts a panel itself.
    pub(crate) fn drop_widget_panels_for_buffer(&mut self, buffer_id: BufferId) {
        for panel_key in self.widget_registry.panels_for_buffer(buffer_id) {
            self.page_anchors.remove(&panel_key);
            self.pane_mirrors.remove(&panel_key);
            self.prose_reveal.borrow_mut().remove(&panel_key);
            self.widget_registry.unmount(&panel_key);
            // The description names the panels, so losing one changes it.
            self.shell_description_stale = true;
            tracing::debug!(
                "Dropped widget panel {} with its buffer {:?}",
                panel_key,
                buffer_id
            );
        }
    }

    /// The element a described panel's widgets are laid out under, per
    /// surface — the root every by-key lookup into that panel is scoped to.
    ///
    /// Three surfaces, three roots, and the pane's is per-leaf for the same
    /// reason `splits::content_key`'s own doc gives: a grid puts several
    /// interiors in one tree, and an unscoped name finds whichever came
    /// first. `panel::interior_key` cannot serve a pane — it maps every
    /// `Slot::Pane` to one number.
    ///
    /// `None` when the surface has no described interior in this frame, which
    /// is the same answer as "the tree did not lay this panel out".
    pub(super) fn panel_subtree_root(
        &self,
        ui: &fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        use crate::view::shell::widgets::Slot;
        match self.slot_of_panel(panel_key) {
            Some(super::PanelSlot::Dock) => {
                ui.find_by_key(&crate::view::shell::panel::interior_key(Slot::Dock))
            }
            Some(super::PanelSlot::Floating) => {
                ui.find_by_key(&crate::view::shell::panel::interior_key(Slot::Floating))
            }
            Some(super::PanelSlot::Sidebar(i)) => {
                ui.find_by_key(&crate::view::shell::panel::interior_key(Slot::Sidebar(i)))
            }
            None => {
                let buffer = self.widget_registry.get(panel_key)?.buffer_id?;
                let leaf = self
                    .window_buffer_panes()
                    .into_iter()
                    .find(|(_, b)| *b == buffer)
                    .map(|(leaf, _)| leaf)?;
                ui.find_by_key(&crate::view::shell::splits::content_key(leaf))
            }
        }
    }

    /// The slot whose described interior this panel is, pane-mounted panels
    /// included — `slot_of_panel` answers only the three slots with a
    /// keyboard layer.
    fn described_slot_of_panel(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<crate::view::shell::widgets::Slot> {
        use crate::view::shell::widgets::Slot;
        match self.slot_of_panel(panel_key) {
            Some(super::PanelSlot::Dock) => return Some(Slot::Dock),
            Some(super::PanelSlot::Floating) => return Some(Slot::Floating),
            Some(super::PanelSlot::Sidebar(i)) => return Some(Slot::Sidebar(i)),
            None => {}
        }
        let buffer = self.widget_registry.get(panel_key)?.buffer_id?;
        self.window_buffer_panes()
            .into_iter()
            .find(|(_, b)| *b == buffer)
            .map(|(leaf, _)| Slot::Pane(leaf))
    }

    /// The page's viewport element, from the anchor bound to it.
    ///
    /// The anchor **is** the host's handle on that window (§3.5), so it is
    /// also the only name the host has for the element: the description keys
    /// the widgets inside the page, not the viewport around them.
    pub(super) fn page_viewport(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        self.page_anchors.get(panel_key)?.target()
    }

    /// Every region a focusable widget of this page occupies, as
    /// `(content row, rows, first column, columns, key)`.
    ///
    /// **Content coordinates, not screen ones.** A child's laid-out rectangle
    /// has the window's offset already taken off it, so putting the offset
    /// back is what turns "where it is on screen" into "where it is in the
    /// page" — which is the space a reading row is in, and the space the
    /// anchor's `reveal` counts.
    ///
    /// **A widget's region is every node carrying its key, not just the one
    /// that takes focus.** A card several rows tall is a Tab stop once and a
    /// place to be many times: the welcome screen's door cards emit a node per
    /// row, all under the card's key, with `focusable` on the row that names
    /// the action. Reading only the focusable node would make the card a
    /// one-row region, so moving down inside it would leave it and take the
    /// Enter the reader aimed at it with them.
    fn page_widget_spans(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> Vec<(u32, u16, u16, u16, String)> {
        let Some(slot) = self.described_slot_of_panel(panel_key) else {
            return Vec::new();
        };
        let (Some(ui), Some(vp)) = (self.shell_ui.as_ref(), self.page_viewport(panel_key)) else {
            return Vec::new();
        };
        let Some(interior) = ui.find_by_key(&crate::view::shell::panel::interior_key(slot)) else {
            return Vec::new();
        };
        let ring_key_of = |el| {
            ui.key_of(el)
                .as_ref()
                .and_then(crate::view::shell::widgets::widget_key_of)
                .map(str::to_string)
        };
        // The region's nodes are in the *node* namespace, the ring's wrappers
        // in the focus one; a widget is both.
        let key_of = |el| {
            ui.key_of(el)
                .as_ref()
                .and_then(crate::view::shell::widgets::widget_key_of_any)
                .map(str::to_string)
        };
        // Only what Tab can reach is a place to be: prose is where "nothing
        // focused" comes from, and a node that cannot take focus must not
        // silently become the answer for its row.
        let tabbable: std::collections::HashSet<String> = ui
            .traversal_order(interior)
            .into_iter()
            .filter_map(ring_key_of)
            .collect();
        let origin = ui.rect_of(vp);
        let (scroll, _) = ui.scroll(vp);
        let mut out = Vec::new();
        let mut stack = vec![interior];
        while let Some(el) = stack.pop() {
            stack.extend(ui.children(el));
            let Some(key) = key_of(el).filter(|k| tabbable.contains(k)) else {
                continue;
            };
            let r = ui.rect_of(el);
            if r.h == 0 || r.w == 0 {
                continue;
            }
            let row = (r.y - origin.y + scroll.y).max(0) as u32;
            let col = (r.x - origin.x + scroll.x).max(0) as u16;
            out.push((row, r.h, col, r.w, key));
        }
        out
    }

    /// The mirror buffer's line `row`, without its newline.
    fn page_line(buffer: &crate::model::buffer::Buffer, row: usize) -> String {
        buffer
            .get_line(row)
            .map(|b| {
                String::from_utf8_lossy(&b)
                    .trim_end_matches('\n')
                    .to_string()
            })
            .unwrap_or_default()
    }

    /// Does a span running `[start, start + width)` cover `col`?
    ///
    /// A zero-width span covers nothing, which is what a zero-width node is:
    /// a marker, not a place.
    fn column_covers(start: u16, width: u16, col: u16) -> bool {
        col >= start && col < start.saturating_add(width)
    }

    /// The widget in `panel_key` that a reader at `(row, col)` is on, or `""`
    /// for none.
    ///
    /// **A focus region is the control's own rectangle: the reader has to be
    /// standing on it, in both axes.** The rule was once "the row is the
    /// region; the column decides which control on it", with no distance cap —
    /// so on a row carrying one control that control was the answer for every
    /// column of the row, and a reader walking down the page's left margin lit
    /// up, and armed Enter on, a button forty columns away that they were
    /// plainly not pointing at. Reaching a control now means going to it.
    ///
    /// **Which is why the reading column is a display column** (see
    /// [`Self::page_follows_caret`]): the spans come off the laid-out tree, so
    /// a byte column would put the reader two columns right of where they are
    /// on any row whose frame is drawn in box glyphs — exactly the rows the
    /// controls are in.
    ///
    /// Nested spans are decided innermost-first (narrowest, ties leftmost): a
    /// card's own key covers every row it occupies, and a control inside it is
    /// the more specific answer for the cells it covers.
    ///
    /// An empty string is an answer, not the absence of one: a reader on a row
    /// with no control at all means *nothing* is focused, and a caller that
    /// read it as "leave focus alone" would keep the last Tab's target armed
    /// under an Enter aimed at prose.
    ///
    /// **A card several rows tall is one region because it is one node.** The
    /// welcome screen's door cards are keyed once and placed once, so their
    /// rectangle covers every row they occupy and a reader anywhere in the card
    /// is on the card. That fell out of the tree rather than having to be
    /// arranged: the projection this replaced had a hit per *row*, and being a
    /// region at all depended on those rows sharing a key.
    fn page_focus_target_at(
        &self,
        panel_key: &crate::widgets::PanelKey,
        row: u32,
        col: u16,
    ) -> String {
        let mut best: Option<(u16, u16, String)> = None;
        for (top, rows, start, width, key) in self.page_widget_spans(panel_key) {
            if row < top || row >= top + rows.max(1) as u32 {
                continue;
            }
            if !Self::column_covers(start, width, col) {
                continue;
            }
            if best
                .as_ref()
                .is_none_or(|(bw, bs, _)| width < *bw || (width == *bw && start < *bs))
            {
                best = Some((width, start, key));
            }
        }
        best.map(|(_, _, k)| k).unwrap_or_default()
    }

    /// Where the reader goes when this widget takes focus: the first cell of
    /// the node that *takes* the focus, which is not the top of its region.
    ///
    /// **The two differ for a card, and each is right for its own question.**
    /// A card's region is every row it occupies, because a reader anywhere in
    /// it is on it; the row it is *seated* on is the one naming the action,
    /// because that is the line the card is about — its frame's top edge is
    /// not somewhere to be. `focusable` marks that row, so the ring's own
    /// element answers this and the region answers the other.
    fn page_anchor_of_widget(
        &self,
        panel_key: &crate::widgets::PanelKey,
        key: &str,
    ) -> Option<(u32, u16)> {
        let slot = self.described_slot_of_panel(panel_key)?;
        let ui = self.shell_ui.as_ref()?;
        let vp = self.page_viewport(panel_key)?;
        let interior = ui.find_by_key(&crate::view::shell::panel::interior_key(slot))?;
        let origin = ui.rect_of(vp);
        let (scroll, _) = ui.scroll(vp);
        // Every node carrying the key, and then the *innermost* of them: a
        // card is a frame around rows that carry its key too, and the frame's
        // top edge is a border rather than a line to be on.
        let mut mine = Vec::new();
        let mut stack = vec![interior];
        while let Some(el) = stack.pop() {
            stack.extend(ui.children(el));
            if ui
                .key_of(el)
                .as_ref()
                .and_then(crate::view::shell::widgets::widget_key_of_any)
                == Some(key)
            {
                mine.push(el);
            }
        }
        mine.iter()
            .filter(|el| !mine.iter().any(|o| o != *el && ui.contains(**el, *o)))
            .map(|el| {
                let r = ui.rect_of(*el);
                (
                    (r.y - origin.y + scroll.y).max(0) as u32,
                    (r.x - origin.x + scroll.x).max(0) as u16,
                )
            })
            .min()
    }

    /// Move the reader onto the region of the widget that just took focus, on
    /// a page that asked for `focusFollowsCursor`.
    ///
    /// The guard is not "is the reader already on that row" but "does the
    /// reader's row already resolve to this widget", which is the same question
    /// the other direction asks — and it has to be, because a card several rows
    /// tall anchors at its top. Arriving at its last row from below focuses the
    /// card; seating the reader on the card's *top* row would then throw them
    /// back over everything they just walked past, and the next Up would do it
    /// again.
    ///
    /// Clearing focus never moves the reader. "Nothing is focused" is what a
    /// reader on prose means; there is no row to go to.
    pub(super) fn seat_reading_row_on_focused_widget(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        new_key: &str,
    ) {
        if new_key.is_empty() {
            return;
        }
        if !self
            .widget_registry
            .get(panel_key)
            .is_some_and(|p| p.focus_follows_cursor)
        {
            return;
        }
        // The spans are read off the tree, so the tree has to carry the panel
        // as it is now.
        self.lay_out_shell_if_stale();
        if let Some((row, col)) = self.page_reading.get(panel_key).copied() {
            if self.page_focus_target_at(panel_key, row, col) == new_key {
                return;
            }
        }
        let Some(at) = self.page_anchor_of_widget(panel_key, new_key) else {
            return;
        };
        self.move_page_reader_to(panel_key, at);
    }

    /// Where a Tab ring should start when nothing is focused and the reader is
    /// where they are: the first focusable at or after that point in the ring's
    /// own order (`forward`), or the last at or before it. Wraps.
    ///
    /// The order is the tree's traversal order, and so is the geometry, so
    /// "before the reader" is asked and answered in one place.
    fn page_ring_seed(
        &self,
        panel_key: &crate::widgets::PanelKey,
        forward: bool,
    ) -> Option<String> {
        let at = self.page_reading.get(panel_key).copied()?;
        // One entry per widget, at its own first cell: the ring has one stop
        // per widget however many nodes carry its key.
        let mut anchors: std::collections::HashMap<String, (u32, u16)> =
            std::collections::HashMap::new();
        for (row, _, col, _, key) in self.page_widget_spans(panel_key) {
            let at = anchors.entry(key).or_insert((row, col));
            *at = (*at).min((row, col));
        }
        let mut ordered: Vec<((u32, u16), String)> =
            anchors.into_iter().map(|(k, at)| (at, k)).collect();
        ordered.sort();
        let found = match forward {
            true => ordered
                .iter()
                .find(|(p, _)| *p >= at)
                .or_else(|| ordered.first()),
            false => ordered
                .iter()
                .rev()
                .find(|(p, _)| *p <= at)
                .or_else(|| ordered.last()),
        };
        found.map(|(_, k)| k.clone())
    }

    /// A press on `pane` at screen `(x, y)` moves that pane's page reader, if
    /// it has one and the press landed inside its window — and arms the
    /// selection sweep the press may turn out to have started.
    ///
    /// Screen coordinates in, content coordinates out ([`Self::page_point_at`])
    /// — the same conversion `page_widget_spans` does, in the other direction.
    pub(super) fn press_moved_the_page_reader(&mut self, pane: LeafId, x: u16, y: u16) {
        let Some(panel_key) = self.page_panel_of_pane(pane) else {
            return;
        };
        let Some(at) = self.page_point_at(&panel_key, x, y, false) else {
            return;
        };
        self.move_page_reader_to(&panel_key, at);
        self.sync_widget_focus_to_reading_row(&panel_key);
        // **The press is also a selection's anchor.** The page's text is the
        // mirror's, and a reader who wants to quote a paragraph of it sweeps
        // the pointer across it exactly as they would over a file. The caret
        // this press just seated is collapsed, so the anchor is where it is;
        // every move of the pointer under the same capture extends from here
        // (`drag_moved_the_page_selection`), and the release leaves the
        // selection standing for Copy.
        self.active_window_mut().mouse_state.drag = Some(
            crate::app::types::PointerDrag::Selection(crate::app::types::SelectionDrag {
                pane,
                anchor: None,
                word_end: None,
            }),
        );
    }

    /// The page panel a pane holds, if it holds one whose focus follows its
    /// reader.
    fn page_panel_of_pane(&self, pane: LeafId) -> Option<crate::widgets::PanelKey> {
        self.widget_registry
            .panel_keys()
            .into_iter()
            .find(|k| {
                self.described_slot_of_panel(k)
                    == Some(crate::view::shell::widgets::Slot::Pane(pane))
            })
            .filter(|k| {
                self.widget_registry
                    .get(k)
                    .is_some_and(|p| p.page && p.focus_follows_cursor)
            })
    }

    /// Screen `(x, y)` as a point in the page's own content, or `None` when
    /// the point is outside its window — unless `clamp`, which pins it to the
    /// nearest cell inside instead, because a drag that leaves the window is
    /// still a drag to the end of what it crossed.
    fn page_point_at(
        &self,
        panel_key: &crate::widgets::PanelKey,
        x: u16,
        y: u16,
        clamp: bool,
    ) -> Option<(u32, u16)> {
        let (ui, vp) = (self.shell_ui.as_ref()?, self.page_viewport(panel_key)?);
        let window = ui.rect_of(vp);
        let (scroll, _) = ui.scroll(vp);
        let (x, y) = (x as i32, y as i32);
        let inside = x >= window.x && x < window.right() && y >= window.y && y < window.bottom();
        if !inside && !clamp {
            return None;
        }
        let x = x.clamp(window.x, window.right().saturating_sub(1).max(window.x));
        let y = y.clamp(window.y, window.bottom().saturating_sub(1).max(window.y));
        Some((
            (y - window.y + scroll.y).max(0) as u32,
            (x - window.x + scroll.x).max(0) as u16,
        ))
    }

    /// A move of the pointer the page's press captured: the selection grows
    /// to wherever it is now.
    ///
    /// Returns whether this pane is a page at all — a pane that is not takes
    /// its drag through the buffer's own path, which needs a screen-to-byte
    /// projection a described pane does not have.
    pub(super) fn drag_moved_the_page_selection(&mut self, pane: LeafId, x: u16, y: u16) -> bool {
        let Some(panel_key) = self.page_panel_of_pane(pane) else {
            return false;
        };
        if self
            .active_window()
            .mouse_state
            .selection_in(pane)
            .is_none()
        {
            return true;
        }
        let Some(at) = self.page_point_at(&panel_key, x, y, true) else {
            return true;
        };
        // Deliberately not `sync_widget_focus_to_reading_row`: a sweep across
        // the page is a statement about its text, and arming every control it
        // crosses under Enter is not part of it.
        self.move_page_reader(&panel_key, at, true);
        true
    }

    /// The mirror buffer's selection as bands of display columns, one per
    /// content row — what the description washes over the page.
    ///
    /// Read off whichever split carries the buffer, the active one first: the
    /// selection is a cursor's, cursors are per split, and a page shown in
    /// two panes is one buffer with two of them.
    pub(super) fn page_selection_bands(&self, buffer_id: BufferId) -> Vec<(u32, u16, u16)> {
        /// A whole-page selection is thousands of rows and a handful of them
        /// are on screen; the cap is a guard against a pathological
        /// description, not a limit anyone can reach by selecting.
        const MAX_BANDS: usize = 8192;
        let window = self.windows.get(&self.active_window);
        let Some(state) = window.and_then(|w| w.buffers.get(&buffer_id)) else {
            return Vec::new();
        };
        let Some((_, view_states)) = window.and_then(|w| w.buffers.splits()) else {
            return Vec::new();
        };
        let active = self.effective_active_split();
        let mut leaves = self.splits_showing_buffer(buffer_id);
        leaves.sort_by_key(|l| *l != active);
        let Some(vs) = leaves.first().and_then(|l| view_states.get(l)) else {
            return Vec::new();
        };
        let mut ranges = vs.buffer_tab_state().cursors.selections();
        ranges.sort_by_key(|r| r.start);
        let mut bands = Vec::new();
        for range in ranges {
            let first = state.buffer.get_line_number(range.start);
            let last = state.buffer.get_line_number(range.end);
            for row in first..=last {
                if bands.len() >= MAX_BANDS {
                    return bands;
                }
                let Some(start) = state.buffer.line_start_offset(row) else {
                    break;
                };
                let line = Self::page_line(&state.buffer, row);
                let from = match row == first {
                    true => display_col_of(&line, range.start.saturating_sub(start)),
                    false => 0,
                };
                // A row inside the selection is selected past its own text,
                // by the one column that stands for the line break it took —
                // the same shape the buffer painter gives a multi-line
                // selection.
                let to = match row == last {
                    true => display_col_of(&line, range.end.saturating_sub(start)),
                    false => display_col_of(&line, line.len()).saturating_add(1),
                };
                if to > from {
                    bands.push((row as u32, from, to));
                }
            }
        }
        bands
    }

    /// Put the reader at `(row, col)` and bring that row into the window.
    ///
    /// The reveal is minimal, which is what following is: a Tab between two
    /// controls of one card must not move the page under them.
    fn move_page_reader_to(&mut self, panel_key: &crate::widgets::PanelKey, at: (u32, u16)) {
        self.move_page_reader(panel_key, at, false);
    }

    /// The same, saying whether the caret it seats takes the selection with
    /// it: a drag over the page is one gesture from its press, so every move
    /// of it extends from where the press left the anchor.
    fn move_page_reader(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        at: (u32, u16),
        extend: bool,
    ) {
        self.page_reading.insert(panel_key.clone(), at);
        if let Some(anchor) = self.page_anchors.get(panel_key) {
            anchor.reveal(at.0);
        }
        self.mirror_page_reader_into_buffer(panel_key, at, extend);
        self.shell_description_stale = true;
    }

    /// Put the mirror buffer's cursor on the row the reader is on.
    ///
    /// **The mirror is where a reading position is *reported* from**, and it
    /// goes on being that: the status bar's `Ln`/`Col`, a plugin's
    /// `cursor_moved`, and a click's line are all read off the buffer under a
    /// described panel. What changed is the direction — the buffer's cursor
    /// used to be the reading position and now follows it — which is what
    /// breaks the loop the page had: nothing resolves focus from the mirror any
    /// more, so a cursor that arrives here cannot come back round as a focus
    /// move.
    ///
    /// The pane shows the tree rather than the mirror, so this scrolls nothing.
    fn mirror_page_reader_into_buffer(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        (row, col): (u32, u16),
        extend: bool,
    ) {
        let Some(buffer_id) = self
            .widget_registry
            .get(panel_key)
            .and_then(|p| p.buffer_id)
        else {
            return;
        };
        let Some(offset) = self.active_window().buffers.get(&buffer_id).and_then(|st| {
            let start = st.buffer.line_start_offset(row as usize)?;
            let end = match st.buffer.line_start_offset(row as usize + 1) {
                // Less the newline that begins the next row.
                Some(next) => next.saturating_sub(1),
                None => st.buffer.len(),
            };
            let line = Self::page_line(&st.buffer, row as usize);
            Some((start + byte_at_display_col(&line, col)).min(end))
        }) else {
            return;
        };
        self.seat_buffer_cursor_selecting(buffer_id, offset, extend);
    }

    /// The other direction: the reader has landed somewhere on a
    /// `focusFollowsCursor` page, so focus goes to whatever focusable widget is
    /// on that row — or to nothing, when the row carries none.
    ///
    /// Clearing is the half that matters most. Without it a movement key leaves
    /// the last Tab's target armed under Enter, three cards up and off screen:
    /// the reader is looking at one thing and the keyboard is pointed at
    /// another.
    fn sync_widget_focus_to_reading_row(&mut self, panel_key: &crate::widgets::PanelKey) {
        let Some((row, col)) = self.page_reading.get(panel_key).copied() else {
            return;
        };
        let next = self.page_focus_target_at(panel_key, row, col);
        if self.widget_registry.focus_key(panel_key) == Some(next.as_str()) {
            return;
        }
        self.set_panel_focus_and_notify(panel_key, next);
        // The focus marker is painted by the render, so the panel has to
        // repaint for the move to be visible at all.
        self.rerender_widget_panel(panel_key);
    }

    /// Every split currently showing `buffer_id`, the leaves of grouped
    /// subtrees included.
    ///
    /// A grouped subtree's leaves are not in `splits_for_buffer` — the
    /// group host owns the outer leaf — so a panel buffer shown inside
    /// one would keep a stale caret without this.
    pub(super) fn splits_showing_buffer(&self, buffer_id: BufferId) -> Vec<LeafId> {
        let (manager, view_states) = self.active_window().splits();
        // A pane whose buffer *tab* is `buffer_id` but which shows a group
        // does not show it: `splits_for_buffer` reads the tree, which only
        // knows tabs, so the view state decides.
        let mut splits: Vec<LeafId> = manager
            .splits_for_buffer(buffer_id)
            .into_iter()
            .filter(|leaf| {
                view_states
                    .get(leaf)
                    .is_none_or(|vs| vs.shown_buffer() == Some(buffer_id))
            })
            .collect();
        for node in self.active_window().grouped_subtrees.values() {
            if let crate::view::split::SplitNode::Grouped { layout, .. } = node {
                for inner_leaf in layout.leaf_split_ids() {
                    if view_states
                        .get(&inner_leaf)
                        .is_some_and(|vs| vs.shown_buffer() == Some(buffer_id))
                        && !splits.contains(&inner_leaf)
                    {
                        splits.push(inner_leaf);
                    }
                }
            }
        }
        splits
    }

    /// Put `buffer_id`'s caret at `position` in every split showing it.
    ///
    /// The editor writes a caret through two routes — the event pipeline
    /// (`Editor::apply_event`, which every user-visible move travels:
    /// arrows, page keys, a click, Goto Line, back/forward, a search
    /// hit) and this one, for the host and plugins seating it directly.
    /// Both end in `sync_widget_focus_to_cursor`, so a
    /// `focusFollowsCursor` panel cannot be reached by a caret move that
    /// leaves its focus behind.
    ///
    /// That is an invariant, not an observation, and it only holds while
    /// **every** direct write goes through here — including the ones that
    /// look like initialisation. `CreateVirtualBufferWithContent`'s
    /// `initialCursorLine` and the display-buffer path both used to call
    /// `set_buffer_cursor_in_splits` themselves, into buffers that can
    /// perfectly well carry a focus-following panel; they call this now.
    #[cfg(feature = "plugins")]
    pub(super) fn seat_buffer_cursor(&mut self, buffer_id: BufferId, position: usize) {
        self.seat_buffer_cursor_selecting(buffer_id, position, false);
    }

    /// The same, saying whether the caret drags a selection behind it. Only
    /// the page's pointer sweep passes `true`: every other seat here is a
    /// placement, and a placement collapses.
    pub(super) fn seat_buffer_cursor_selecting(
        &mut self,
        buffer_id: BufferId,
        position: usize,
        extend: bool,
    ) {
        let splits = self.splits_showing_buffer(buffer_id);
        if splits.is_empty() {
            tracing::warn!("No splits found for buffer {:?}", buffer_id);
        }
        if self.active_window().buffers.get(&buffer_id).is_none() {
            tracing::warn!("Buffer {:?} not found for a caret move", buffer_id);
            return;
        }
        self.active_window_mut()
            .set_buffer_cursor_in_splits_selecting(buffer_id, position, &splits, extend);
    }

    /// Arm the dock's keyboard scrollbar flash: if `panel_key` is the
    /// mounted dock panel, record a visibility deadline
    /// [`super::DOCK_SCROLLBAR_FLASH`] from now on the editor's
    /// `time_source` (so tests can drive expiry on the logical clock).
    /// No-op for the centered modal / anchored popups — their scrollbars
    /// are always visible.
    fn flash_dock_scrollbar(&mut self, panel_key: &crate::widgets::PanelKey) {
        let until = self.time_source().now() + super::DOCK_SCROLLBAR_FLASH;
        if let Some(dock) = self.dock.as_mut() {
            if &dock.panel_key == panel_key {
                dock.scrollbar_flash_until = Some(until);
            }
        }
    }

    /// Editor-tick check: clear an expired dock scrollbar flash and
    /// request a repaint so the bar disappears without waiting for the
    /// next input event. Returns `true` when a redraw is needed (the
    /// deadline just passed). While the flash is still live, no work is
    /// done here — the renderer keeps showing the bar and the main loop's
    /// idle poll (≤50ms) guarantees a tick lands shortly after expiry.
    pub(crate) fn check_dock_scrollbar_flash_expiry(&mut self) -> bool {
        let now = self.time_source().now();
        if let Some(dock) = self.dock.as_mut() {
            if dock.scrollbar_flash_until.is_some_and(|t| now >= t) {
                dock.scrollbar_flash_until = None;
                return true;
            }
        }
        false
    }

    /// The keymap a panel's keys resolve against once its focused control
    /// has passed them: the plugin mode its interior names.
    ///
    /// Per slot, because a mode reaches a panel two ways. A dock or a
    /// floating panel names the mode it mounted with, and one mounted
    /// without a mode has no keymap: the window's editor mode and the
    /// editor-wide input mode (vi's) belong to the buffer, so a panel that
    /// borrowed them would hand its arrows and Esc to whichever plugin owns
    /// them. A pane's
    /// panel resolves against its buffer's mode (`setBufferMode`). A sidebar
    /// section takes its keys through `widget_event` and never through a
    /// mode, so it has none. Read by the description (the capture leg's
    /// shortcuts) and by `dispatch_widget_panel_key` (everything else) — one
    /// answer for both.
    pub(crate) fn panel_keymap(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<crate::view::shell::panel::Keymap> {
        let mode = match self.slot_of_panel(panel_key) {
            Some(slot @ (super::PanelSlot::Dock | super::PanelSlot::Floating)) => {
                self.panel(slot)?.mode.clone()?
            }
            Some(super::PanelSlot::Sidebar(_)) => return None,
            None => {
                let buffer = self.widget_registry.get(panel_key)?.buffer_id?;
                self.buffer_mode(buffer)?.to_string()
            }
        };
        Some(crate::view::shell::panel::Keymap {
            mode,
            resolver: self.keybindings.clone(),
            chord: self.active_window().chord_state.clone(),
        })
    }

    /// The row budget auto-sized (`visible_rows: None`) lists/trees inside
    /// this panel size themselves to. A left dock spans the terminal height;
    /// a centered modal takes its `height_pct` share.
    ///
    /// **Two rows come off, and only one arm has a frame to justify them.**
    /// For the centred and anchored panel the reservation is the box's own
    /// border, and the number is not in competition with layout: the box is
    /// `Sizing::Auto` (`view::shell::panel::layer_for`), so the budget
    /// decides the content's height and `Auto` measures around it — one
    /// authority with the layout following, not two answers.
    ///
    /// The dock is the arm where that argument does not hold. Its rectangle is
    /// the full terminal height (`Editor::compute_dock_split`) and its column
    /// has no border — the divider is a *column*, which the column's own
    /// description accounts for separately (`view::shell::dock`) — so nothing in
    /// the dock's geometry spends these two rows. What does spend them is the
    /// orchestrator's own layout: it pads below its tree so its hint bar lands
    /// on the column's last two rows. That makes the number a plugin's
    /// convention wearing a frame's name, and the honest replacement is the
    /// one `splits::panel_content` already uses for a pane — take the budget
    /// from `LayoutInfo::constraints.max_h` inside `dock::column`'s existing
    /// `layout_reader`, which is the height the column really has. It is not
    /// done here because the two are not equal and the difference is the dock
    /// e2e suite's to adjudicate, not a reader's.
    pub(super) fn floating_panel_inner_height(&self, slot: super::PanelSlot) -> Option<u32> {
        let term_h = (self.terminal_height.max(1)) as u32;
        // A section's budget is the body rows the last frame resolved it
        // to: its height is the column's to decide, not a share of the
        // terminal's.
        if let super::PanelSlot::Sidebar(i) = slot {
            let sec = self.sidebar_sections.get(i)?;
            sec.panel.as_ref()?;
            return Some((sec.resolved as u32).max(1));
        }
        let panel = self.panel(slot)?;
        let h = match panel.placement {
            super::PanelPlacement::LeftDock => term_h,
            _ => {
                let pct = panel.height_pct.clamp(1, 100) as u32;
                (term_h * pct) / 100
            }
        };
        Some(h.saturating_sub(2).max(3))
    }

    /// Restore keyboard focus to a (docked) floating panel that was
    /// previously blurred — typically a mouse click landing back inside
    /// the dock's column after the user dived into the editor. Sets
    /// the panel's `focused` flag and fires a `focus` widget_event so
    /// the owning plugin can update any mirror of the focused state
    /// (the orchestrator's `dockBlurred`, for instance). Symmetric
    /// with [`Editor::blur_floating_panel`], which has always fired
    /// `blur` on the inverse transition.
    ///
    /// Unlike [`PanelHost::set_panel_focus_and_notify`](crate::app::panel_host::PanelHost::set_panel_focus_and_notify) this fires the
    /// `focus` event even when the *inner* focus_key hasn't changed —
    /// the dive only flipped overall focus, not the active widget, so
    /// the inner key is identical on re-focus and the "key-changed"
    /// short-circuit would silently drop the event. That short-circuit
    /// was the original bug: the host updated `dock.focused` but the
    /// plugin's mirror stayed stale, and the dock's debounced
    /// dock-switch then aborted at its `dockBlurred` guard.
    pub(super) fn refocus_floating_panel(&mut self, slot: super::PanelSlot) {
        let Some(panel_key) = self.panel(slot).map(|f| f.panel_key.clone()) else {
            return;
        };
        if slot == super::PanelSlot::Dock {
            self.dock_passed_key_pending = false;
        }
        if let Some(f) = self.panel_mut(slot) {
            f.focused = true;
        }
        // Refocused on purpose, and the plugin is told so below: whatever a
        // layer over the dock had covered is moot.
        if slot == super::PanelSlot::Dock {
            self.dock_covered = false;
        }
        // The panel's keyboard is a fact the description reads (its keys
        // layer, its marks), so the tree is stale until it is rebuilt.
        self.shell_description_stale = true;
        let widget_key = self
            .widget_registry
            .get(&panel_key)
            .map(|p| p.focus_key.clone())
            .unwrap_or_default();
        tracing::debug!(
            target: "fresh::dock",
            panel = %panel_key,
            ?slot,
            widget_key = %widget_key,
            "refocus_floating_panel: firing unconditional `focus` widget_event"
        );
        self.fire_widget_event(
            &panel_key,
            widget_key,
            "focus".to_string(),
            serde_json::json!({ "previous": "(re-focus)" }),
        );
    }

    /// Return keyboard focus to the editor while leaving a (docked)
    /// floating panel visible. Clears the panel's `focused` flag and
    /// fires a `blur` widget_event so the owning plugin can react
    /// (e.g. drop its editor mode). No-op when no panel is mounted.
    /// Shared by the Esc handler, the editor-click handler, and the
    /// `FloatingPanelControl{op:"blur"}` command.
    pub(super) fn blur_floating_panel(&mut self, slot: super::PanelSlot) {
        self.blur_floating_panel_with(slot, serde_json::json!({}));
    }

    /// [`Self::blur_floating_panel`] for a key the panel gave up the keyboard
    /// to pass on (an unhandled chord such as Ctrl+P). The `blur` says so
    /// (`passed_on: true`), so the plugin can tell a panel left to run a
    /// command — whose result may hand the keyboard back to it — from one the
    /// user left (#3136).
    pub(super) fn blur_floating_panel_passing_key(&mut self, slot: super::PanelSlot) {
        self.blur_floating_panel_with(slot, serde_json::json!({ "passed_on": true }));
        if slot == super::PanelSlot::Dock {
            self.dock_passed_key_pending = true;
        }
    }

    /// The command a key passed on from the dock ran is over once a later
    /// key arrives with no prompt open (a palette the key opened has closed,
    /// confirmed or not): tell the dock it was left, with a plain `blur`, so
    /// that the plugin stops counting it as still holding the keyboard. A
    /// picker the command floated over the dock has already noted that the
    /// dock had it.
    pub(super) fn end_dock_passed_key(&mut self) {
        if !self.dock_passed_key_pending || self.active_window().prompt.is_some() {
            return;
        }
        self.dock_passed_key_pending = false;
        if self.dock.as_ref().is_some_and(|d| !d.focused) {
            self.blur_floating_panel(super::PanelSlot::Dock);
        }
    }

    fn blur_floating_panel_with(&mut self, slot: super::PanelSlot, payload: serde_json::Value) {
        let Some(panel_key) = self.panel(slot).map(|f| f.panel_key.clone()) else {
            return;
        };
        if let Some(f) = self.panel_mut(slot) {
            f.focused = false;
        }
        // Blurred on purpose, and the plugin is told so below; a cover a
        // layer over the dock had put on it is over with the layer's keyboard.
        if slot == super::PanelSlot::Dock {
            self.dock_covered = false;
        }
        // The blur is a focus write: the description marks the pane behind
        // the panel now, and the tree must say so before the next key is
        // routed over it (`Editor::get_key_context`).
        self.shell_description_stale = true;
        tracing::debug!(
            target: "fresh::dock",
            panel = %panel_key,
            ?slot,
            "blur_floating_panel: firing `blur` widget_event"
        );
        let widget_key = self
            .widget_registry
            .get(&panel_key)
            .map(|p| p.focus_key.clone())
            .unwrap_or_default();
        self.fire_widget_event(&panel_key, widget_key, "blur".to_string(), payload);
    }

    /// Handle CloseSplit command
    pub(super) fn handle_close_split(&mut self, split_id: SplitId) {
        // Plugin sends arbitrary SplitId — convert to LeafId at the boundary
        let leaf_id = LeafId(split_id);
        match self
            .active_window_mut()
            .split_manager_mut()
            .close_split(leaf_id)
        {
            Ok(()) => {
                // Clean up the view state for the closed split
                self.active_window_mut()
                    .split_view_states_mut()
                    .remove(&leaf_id);
                // Drop the closed split from every terminal's scrollback set.
                self.active_window_mut()
                    .forget_split_terminal_modes(leaf_id);
                // The surviving panes just grew into the closed split's
                // space — reflow through the layout funnel so their
                // terminals are resized, same as `close_active_split`.
                self.relayout();
                tracing::info!("Closed split {:?}", split_id);
            }
            Err(e) => {
                tracing::warn!("Failed to close split {:?}: {}", split_id, e);
            }
        }
    }

    /// Handle RefreshLines command
    pub(super) fn handle_refresh_lines(&mut self, buffer_id: BufferId) {
        // Clear seen_byte_ranges for this buffer so all visible lines will be re-processed
        // on the next render. This is useful when a plugin is enabled and needs to
        // process lines that were already marked as seen.
        self.active_window_mut().seen_byte_ranges.remove(&buffer_id);
        // Request a render so the lines_changed hook fires
        #[cfg(feature = "plugins")]
        {
            self.plugin_render_requested = true;
        }
    }

    /// Flush pending grammars: spawn a background rebuild if any ReloadGrammars
    /// commands were received during this command batch.
    ///
    /// Called after processing all plugin commands in a batch, so that multiple
    /// RegisterGrammar+ReloadGrammars pairs result in only one rebuild.
    /// The rebuild happens on a background thread; when complete, a
    /// `GrammarRegistryBuilt` message swaps in the new registry.
    ///
    /// On the first call, this triggers the deferred full grammar build
    /// (user grammars + language packs + any plugin grammars accumulated so far).
    pub(super) fn flush_pending_grammars(&mut self) {
        // On the first call, start the deferred full grammar build.
        // This includes any plugin grammars that were registered during init,
        // so we get everything in a single builder.build() pass.
        if self.needs_full_grammar_build {
            self.needs_full_grammar_build = false;
            self.grammar_reload_pending = false;

            // Drain all pending grammars to include in the initial build
            let additional: Vec<_> = self
                .pending_grammars
                .drain(..)
                .map(|g| crate::primitives::grammar::GrammarSpec {
                    language: g.language.clone(),
                    path: std::path::PathBuf::from(g.grammar_path),
                    extensions: g.extensions.clone(),
                })
                .collect();

            // Update config.languages with the extensions so detect_language() works
            for crate::primitives::grammar::GrammarSpec {
                language,
                extensions,
                ..
            } in &additional
            {
                let lang_config = self
                    .config_mut()
                    .languages
                    .entry(language.clone())
                    .or_default();
                for ext in extensions {
                    if !lang_config.extensions.contains(ext) {
                        lang_config.extensions.push(ext.clone());
                    }
                }
            }

            let callback_ids: Vec<_> = self.pending_grammar_callbacks.drain(..).collect();
            self.start_background_grammar_build(additional, callback_ids);
            return;
        }

        if !self.grammar_reload_pending {
            return;
        }
        self.grammar_reload_pending = false;

        // If a background build is already in progress, it will call
        // flush_pending_grammars() again when it completes — so just
        // re-arm the flag and return.
        if self.grammar_build_in_progress {
            self.grammar_reload_pending = true;
            tracing::debug!("Grammar build in progress, deferring flush");
            return;
        }

        use std::path::PathBuf;

        if self.pending_grammars.is_empty() {
            tracing::debug!("Grammar reload requested but no pending grammars");
            return;
        }

        // Deduplicate: skip grammars whose extensions are all already mapped
        // in the current registry (meaning the grammar was already loaded by
        // for_editor or a previous build).
        let pending_before = self.pending_grammars.len();
        self.pending_grammars.retain(|g| {
            // Check if ALL extensions for this grammar are already mapped
            let all_mapped = !g.extensions.is_empty()
                && g.extensions
                    .iter()
                    .all(|ext| self.grammar_registry.find_by_extension(ext).is_some());
            if all_mapped {
                tracing::debug!(
                    "Skipping already-loaded grammar '{}' (extensions {:?} already mapped)",
                    g.language,
                    g.extensions
                );
                false
            } else {
                true
            }
        });
        if pending_before != self.pending_grammars.len() {
            tracing::info!(
                "Deduplicated pending grammars: {} -> {}",
                pending_before,
                self.pending_grammars.len()
            );
        }

        if self.pending_grammars.is_empty() {
            tracing::info!(
                "All pending grammars already loaded, resolving callbacks without rebuild"
            );
            // Resolve callbacks immediately — no rebuild needed
            #[cfg(feature = "plugins")]
            for cb_id in self.pending_grammar_callbacks.drain(..) {
                self.plugin_manager
                    .read()
                    .unwrap()
                    .resolve_callback(cb_id, "null".to_string());
            }
            #[cfg(not(feature = "plugins"))]
            self.pending_grammar_callbacks.clear();
            return;
        }

        tracing::info!(
            "Flushing {} pending grammars via background rebuild",
            self.pending_grammars.len()
        );

        // Collect pending grammars
        let additional: Vec<crate::primitives::grammar::GrammarSpec> = self
            .pending_grammars
            .drain(..)
            .map(|g| crate::primitives::grammar::GrammarSpec {
                language: g.language.clone(),
                path: PathBuf::from(g.grammar_path),
                extensions: g.extensions.clone(),
            })
            .collect();

        // Update config.languages with the extensions so detect_language() works
        for crate::primitives::grammar::GrammarSpec {
            language,
            extensions,
            ..
        } in &additional
        {
            let lang_config = self
                .config_mut()
                .languages
                .entry(language.clone())
                .or_default();
            for ext in extensions {
                if !lang_config.extensions.contains(ext) {
                    lang_config.extensions.push(ext.clone());
                }
            }
        }

        // Collect pending callback IDs to resolve when build completes
        let callback_ids: Vec<_> = self.pending_grammar_callbacks.drain(..).collect();

        // Spawn background rebuild
        let base_registry = std::sync::Arc::clone(&self.grammar_registry);
        if let Some(bridge) = &self.async_bridge {
            let sender = bridge.sender();
            self.grammar_build_in_progress = true;
            std::thread::Builder::new()
                .name("grammar-rebuild".to_string())
                .spawn(move || {
                    use crate::primitives::grammar::GrammarRegistry;
                    match GrammarRegistry::with_additional_grammars(&base_registry, &additional) {
                        Some(new_registry) => {
                            // Ok to ignore: receiver may be gone if app is shutting down.
                            drop(sender.send(
                                crate::services::async_bridge::AsyncMessage::GrammarRegistryBuilt {
                                    registry: std::sync::Arc::new(new_registry),
                                    callback_ids,
                                },
                            ));
                        }
                        None => {
                            tracing::error!("Failed to rebuild grammar registry in background");
                            // Still send the message so callbacks get resolved (even on failure)
                            drop(sender.send(
                                crate::services::async_bridge::AsyncMessage::GrammarRegistryBuilt {
                                    registry: base_registry,
                                    callback_ids,
                                },
                            ));
                        }
                    }
                })
                .ok();
        }
    }

    // ==================== Project Grep ====================

    /// Retry deferred virtual-buffer animations now that the frame's
    /// layout has placed the panes. Called from render() after layout but before
    /// animations.apply_all so the first frame of the effect lands in
    /// the same render pass.
    pub(crate) fn drain_pending_vb_animations(&mut self) {
        if self.pending_vb_animations.is_empty() {
            return;
        }
        let pending = std::mem::take(&mut self.pending_vb_animations);
        for (id, buffer_id, kind) in pending {
            match self.virtual_buffer_screen_rect(buffer_id) {
                Some(area) => {
                    let animation_kind = translate_plugin_animation_kind(kind);
                    self.active_window_mut().animations.start_with_id(
                        crate::view::animation::AnimationId::from_raw(id),
                        area,
                        animation_kind,
                    );
                }
                None => {
                    // Still not visible; keep pending for next frame.
                    self.pending_vb_animations.push((id, buffer_id, kind));
                }
            }
        }
    }

    /// Look up the on-screen Rect currently occupied by `buffer_id`, if any.
    /// Reads from the cached split layout captured in the last render pass.
    pub(crate) fn virtual_buffer_screen_rect(
        &self,
        buffer_id: BufferId,
    ) -> Option<ratatui::layout::Rect> {
        self.pane_content_rect_for_buffer(buffer_id)
    }
}

/// Panel pointer machinery shared by every mounted floating panel (the dock
/// and the centered modal): the text drag and dismissal.
///
/// **What is no longer here.** The cell→widget probe, the list scrollbar's
/// press and drag, the dropdown pop-over's click and the wheel all resolved a
/// screen cell against rectangles the interior painter or the text projection
/// had recorded. Every mounted panel is described now: its widgets are nodes
/// that answer their own presses, its lists are viewports whose wheel the
/// library chains into and whose bar captures the pointer itself. What
/// survives here is what a *node* cannot answer: a drag through text inside a
/// widget, and closing the panel.
impl Editor {
    /// Right-click hit-test against a floating widget panel. Resolves the
    /// cell under the cursor to a widget and — only when it lands on a
    /// `list` row — fires a `widget_event` with `event_type: "context"`
    /// (carrying the same `{ index, key, list_key }` payload a left-click
    /// "select" would). Plugins use this to raise a context menu for the
    /// right-clicked row. Returns `true` when a context event fired (so the
    /// caller swallows the click). Clicks on non-list widgets, padding, or
    /// outside the inner rect return `false`.
    /// Raise a widget's context menu from a hit the caller already has.
    ///
    /// **The half that was never the probe's.** Deciding *which* widget a
    /// right press belongs to is geometry; deciding what a right press on it
    /// means is not. The panel answers the first itself — its widgets are
    /// nodes with rectangles — and hands the hit here. There is no other
    /// producer left: the runtime's own right-press probe over the box arena
    /// went in 2.4 and the left-press one in S7, so this is the whole of the
    /// second half rather than the shared end of two paths.
    pub(super) fn fire_widget_context(
        &mut self,
        slot: super::PanelSlot,
        hit: &crate::widgets::WidgetEvent,
        col: u16,
        row: u16,
    ) -> bool {
        let panel_key = match self.panel(slot) {
            Some(fwp) => fwp.panel_key.clone(),
            None => return false,
        };
        // A right-click raises a menu for a session row, not for a button or
        // empty padding: only kinds that declared the capability answer.
        if !hit.context_click {
            return false;
        }
        let mut payload = hit.payload.clone();
        // Carry the screen cell so the plugin can anchor its popup at the
        // click (the list `select` payload only has the row index).
        if let Some(obj) = payload.as_object_mut() {
            obj.insert("col".to_string(), serde_json::json!(col));
            obj.insert("row".to_string(), serde_json::json!(row));
        }
        if !self
            .plugin_manager
            .read()
            .unwrap()
            .has_subscribers("widget_event")
        {
            return false;
        }
        self.fire_widget_event(
            &panel_key,
            hit.widget_key.clone(),
            "context".to_string(),
            payload,
        );
        true
    }

    pub(super) fn dismiss_floating_panel_with_cancel(&mut self, slot: super::PanelSlot) {
        let panel_key = match self.panel(slot) {
            Some(f) => f.panel_key.clone(),
            None => return,
        };
        let widget_key = self
            .widget_registry
            .get(&panel_key)
            .map(|p| p.focus_key.clone())
            .unwrap_or_default();
        self.fire_widget_event(
            &panel_key,
            widget_key,
            "cancel".to_string(),
            serde_json::json!({}),
        );
        if let Some(o) = self.panel_opt_mut(slot) {
            *o = None;
        }
        let _ = self.widget_registry.unmount(&panel_key);
    }

    /// **The tree's focus entered or left a panel's interior** — for the dock,
    /// the one panel another layer opens over while it keeps its keyboard.
    ///
    /// A focused dock stays focused under a centred panel (its layer is
    /// covered, not dropped), so the move out and back in is the tree's alone
    /// and the owning plugin hears it the way it always heard a dock losing
    /// and regaining the keyboard: a `blur`, then a `focus` marked
    /// `previous: "(re-focus)"`. A dock that is not focused was blurred on
    /// purpose, and that path told the plugin already.
    pub(super) fn panel_keyboard_changed(
        &mut self,
        slot: crate::view::shell::widgets::Slot,
        held: bool,
    ) {
        if slot != crate::view::shell::widgets::Slot::Dock {
            return;
        }
        let Some(dock) = self.dock.as_ref() else {
            return;
        };
        if !dock.focused {
            self.dock_covered = false;
            return;
        }
        let panel_key = dock.panel_key.clone();
        let widget_key = self
            .widget_registry
            .focus_key(&panel_key)
            .map(str::to_string)
            .unwrap_or_default();
        match (held, self.dock_covered) {
            (false, false) => {
                self.dock_covered = true;
                self.fire_widget_event(
                    &panel_key,
                    widget_key,
                    "blur".to_string(),
                    serde_json::json!({ "covered": true }),
                );
            }
            (true, true) => {
                self.dock_covered = false;
                self.fire_widget_event(
                    &panel_key,
                    widget_key,
                    "focus".to_string(),
                    serde_json::json!({ "previous": "(re-focus)" }),
                );
            }
            _ => {}
        }
    }
}

/// The display column a byte offset sits at within `line`.
///
/// The page's rows are text and its spans are cells, and these two are where
/// the one becomes the other. A byte column is what a buffer cursor is; a
/// display column is what the tree laid out, what a press lands on, and what
/// a selection is washed across.
fn display_col_of(line: &str, byte: usize) -> u16 {
    use unicode_width::UnicodeWidthChar;
    let mut cols = 0usize;
    for (at, ch) in line.char_indices() {
        if at >= byte {
            break;
        }
        cols += ch.width().unwrap_or(0);
    }
    cols.min(u16::MAX as usize) as u16
}

/// The byte offset at display column `col` of `line` — the start of the
/// character covering that cell, and the line's length past its end.
pub(super) fn byte_at_display_col(line: &str, col: u16) -> usize {
    use unicode_width::UnicodeWidthChar;
    let mut cols = 0usize;
    for (at, ch) in line.char_indices() {
        if cols >= col as usize {
            return at;
        }
        cols += ch.width().unwrap_or(0);
    }
    line.len()
}

impl crate::app::window::Window {
    /// Mark every view of `buffer_id` as non-horizontally-scrollable.
    ///
    /// Called on each widget-panel repaint rather than once at mount:
    /// a panel that is hidden and shown again gets a fresh
    /// `SplitViewState`, and the flag has to land on that one too.
    pub(super) fn pin_widget_panel_horizontal_scroll(&mut self, buffer_id: BufferId) {
        for vs in self.split_view_states_mut().values_mut() {
            if let Some(bs) = vs.buffer_state_mut(buffer_id) {
                bs.viewport.horizontal_scroll_enabled = false;
                bs.viewport.left_column = 0;
            }
        }
    }
}

/// The editor's drags of panel rows: its own fields, its clock (the one
/// its animations run on) and the panel a slot is about.
impl super::panel_drag::DragHost for Editor {
    fn widget_drag(&self) -> Option<&super::panel_drag::WidgetDrag> {
        self.widget_drag.as_ref()
    }
    fn widget_drag_mut(&mut self) -> &mut Option<super::panel_drag::WidgetDrag> {
        &mut self.widget_drag
    }
    fn board_motion(&self) -> Option<&super::board_motion::BoardMotion> {
        self.board_motion.as_ref()
    }
    fn board_motion_mut(&mut self) -> &mut Option<super::board_motion::BoardMotion> {
        &mut self.board_motion
    }
    fn tree_move_previews(&self) -> &[super::tree_move_preview::TreeMovePreview] {
        &self.tree_move_previews
    }
    fn tree_move_previews_mut(&mut self) -> &mut Vec<super::tree_move_preview::TreeMovePreview> {
        &mut self.tree_move_previews
    }
    fn drag_now(&self) -> std::time::Instant {
        self.time_source().now()
    }
    fn animations(&self) -> bool {
        self.config.editor.animations
    }
    fn panel_of_slot(
        &self,
        slot: &crate::view::shell::widgets::Slot,
    ) -> Option<crate::widgets::PanelKey> {
        self.panel_key_of_slot(slot)
    }
}

/// The editor as a host of plugin widget panels: one shell tree every
/// mounted panel is laid out in, panels found in it by the slot they are
/// mounted in, events delivered through the plugin manager, and the page
/// reader following a page's focus. The behaviour is `PanelHost`'s.
impl super::panel_host::PanelHost for Editor {
    fn widget_registry(&self) -> &crate::widgets::WidgetRegistry {
        &self.widget_registry
    }
    fn widget_registry_mut(&mut self) -> &mut crate::widgets::WidgetRegistry {
        &mut self.widget_registry
    }
    fn panel_ui(
        &self,
        _panel_key: &crate::widgets::PanelKey,
    ) -> Option<&fresh_ui::Ui<crate::view::shell::msg::UiMsg>> {
        self.shell_ui.as_ref()
    }
    fn take_panel_ui(
        &mut self,
        _panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::Ui<crate::view::shell::msg::UiMsg>> {
        self.shell_ui.take()
    }
    fn restore_panel_ui(
        &mut self,
        _panel_key: &crate::widgets::PanelKey,
        ui: fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
    ) {
        self.shell_ui = Some(ui);
    }
    fn panel_root(
        &self,
        ui: &fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        self.panel_subtree_root(ui, panel_key)
    }
    fn panel_interior(
        &self,
        ui: &fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        let slot = self.described_slot_of_panel(panel_key)?;
        ui.find_by_key(&crate::view::shell::panel::interior_key(slot))
    }
    fn keyboard_interior(
        &self,
        ui: &fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
        panel_key: &crate::widgets::PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        use crate::view::shell::widgets::Slot;
        let slot = match self.slot_of_panel(panel_key)? {
            super::PanelSlot::Dock => Slot::Dock,
            super::PanelSlot::Floating => Slot::Floating,
            super::PanelSlot::Sidebar(i) => Slot::Sidebar(i),
        };
        ui.find_by_key(&crate::view::shell::panel::interior_key(slot))
    }
    fn lay_out_if_stale(&mut self) {
        self.lay_out_shell_if_stale();
    }
    fn mark_description_stale(&mut self) {
        self.shell_description_stale = true;
    }
    fn apply_ui_messages(&mut self, msgs: Vec<crate::view::shell::msg::UiMsg>) {
        // Default `EventFacts`: they describe the pointer event a message was
        // produced *by*, and there isn't one — the host asked for this move.
        self.apply_shell_messages(msgs, Default::default());
    }
    fn panel_markdown_ink(&self) -> crate::view::shell::panel::MarkdownInk {
        self.markdown_ink()
    }
    fn prose_reveal(
        &self,
        panel_key: &crate::widgets::PanelKey,
    ) -> std::rc::Rc<fresh_ui::behavior::anchor::Anchor> {
        self.prose_reveal_for(panel_key)
    }
    fn emit_widget_event(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: String,
        event_type: String,
        payload: serde_json::Value,
    ) {
        self.fire_widget_event(panel_key, widget_key, event_type, payload);
    }
    fn copy_to_clipboard(&mut self, text: String) {
        self.clipboard.copy(text);
    }
    fn flash_scrollbar(&mut self, panel_key: &crate::widgets::PanelKey) {
        self.flash_dock_scrollbar(panel_key);
    }
    /// On a `focusFollowsCursor` page the caret is half of what focus is,
    /// so it comes along — re-entrantly, at most once: see
    /// `PanelHost::set_panel_focus_and_notify`. `seat_focus_depth` makes
    /// that an assertion.
    fn focus_decided(&mut self, panel_key: &crate::widgets::PanelKey, new_key: &str) {
        self.seat_focus_depth += 1;
        debug_assert!(
            self.seat_focus_depth <= 2,
            "focus/reader sync recursed past its one re-entry: focus and the reading \
             row disagree after a seat, which means `page_anchor_of_widget` and \
             `page_focus_target_at` are not settling on the same widget"
        );
        self.seat_reading_row_on_focused_widget(panel_key, new_key);
        self.seat_focus_depth -= 1;
    }
    /// A plugin that focuses its search field from a hotkey means the
    /// reader to be at that field.
    fn focus_set_by_plugin(&mut self, panel_key: &crate::widgets::PanelKey, widget_key: &str) {
        self.seat_reading_row_on_focused_widget(panel_key, widget_key);
    }
    /// A page whose focus follows its reader starts a walk from where the
    /// reader is.
    fn focus_ring_seed(
        &self,
        panel_key: &crate::widgets::PanelKey,
        forward: bool,
    ) -> Option<String> {
        let follows_reader = self
            .widget_registry
            .get(panel_key)
            .is_some_and(|p| p.page && p.focus_follows_cursor);
        match follows_reader {
            true => self.page_ring_seed(panel_key, forward),
            false => None,
        }
    }
    /// The panel's projection cache keeps only the trees the new spec has.
    fn spec_replaced(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        spec: &fresh_core::api::WidgetSpec,
    ) {
        if let Some(p) = self.tree_projections.borrow().get(panel_key) {
            p.retain_trees_of(spec);
        }
    }
    fn start_move_preview(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: String,
        source_key: String,
        after_key: Option<String>,
        label: String,
    ) {
        self.start_tree_move_preview(panel_key, widget_key, source_key, after_key, label);
    }
    fn end_move_preview(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        commit: bool,
    ) {
        self.end_tree_move_preview(panel_key, widget_key, commit);
    }
    fn panel_key_meaning(
        &self,
        view: &crate::input::router::WidgetPanelView,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> crate::input::router::WidgetKeyOutcome {
        let kb = self.keybindings.read().unwrap();
        crate::input::router::widget_panel_key(view, &kb, code, modifiers)
    }
    fn panel_mode_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        self.editor_panel_mode_key(panel_key, code, modifiers)
    }
    fn paste_into_panel(&mut self, panel_key: &crate::widgets::PanelKey) {
        self.editor_paste_into_panel(panel_key);
    }
    fn prose_drag_mut(&mut self) -> &mut Option<(crate::widgets::PanelKey, String)> {
        &mut self.prose_drag
    }
}

#[cfg(test)]
mod tests {
    use super::Editor;
    use crate::app::panel_host::PanelHost as _;
    use crate::config::Config;
    use crate::config_io::DirectoryContext;
    use fresh_core::api::WidgetSpec;
    use fresh_editor_core::model::host_path::{AsHostPath, PathStyle};
    use std::sync::Arc;
    use tempfile::TempDir;

    fn make_editor() -> (Editor, TempDir) {
        let temp_dir = TempDir::new().unwrap();
        let dir_context = DirectoryContext::for_testing(temp_dir.path());
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(crate::model::filesystem::StdFileSystem);
        let mut editor = Editor::new(
            Config::default(),
            80,
            24,
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            fs,
        )
        .unwrap();
        // Pin the dock to the 30 columns `frame_the_shell` hands the tree.
        editor.set_dock_width_cols(30);
        (editor, temp_dir)
    }

    fn dock_panel(panel_key: crate::widgets::PanelKey) -> crate::app::FloatingWidgetState {
        crate::app::FloatingWidgetState {
            panel_key,
            width_pct: 30,
            height_pct: 100,
            placement: crate::app::PanelPlacement::LeftDock,
            focused: true,
            mode: None,
            scrollbar_zone_hovered: false,
            scrollbar_flash_until: None,
            fullscreen: false,
            fill: false,
            frameless: false,
            focus_marker: false,
            label_align: Default::default(),
            title: None,
            closable: false,
            hovered_widget_key: String::new(),
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
        }
    }

    /// One frame of the shell's tree, without a terminal.
    ///
    /// **`Editor::lay_out_shell_tree`, not a re-spelling of it.** This used to
    /// repeat the take/frame/put-back sequence `render` performs, which meant
    /// a step deleted from `render` was still taken here and the tests went on
    /// passing — including the one guarding #3137, whose whole subject is a
    /// call `render` makes after the frame. Calling the same function is what
    /// makes that test able to fail.
    fn frame_the_shell(editor: &mut Editor) {
        use ratatui::layout::Rect;
        let dock = Rect::new(0, 0, 30, 24);
        let chrome = Rect::new(30, 0, 50, 24);
        let shell = editor.shell_frame((Some(dock), chrome));
        editor.lay_out_shell_tree(shell, fresh_ui::Size::new(80, 24));
    }

    fn button(key: &str) -> WidgetSpec {
        WidgetSpec::Button {
            label: key.into(),
            focused: false,
            intent: Default::default(),
            key: Some(key.into()),
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
        }
    }

    fn list_of(n: usize) -> WidgetSpec {
        WidgetSpec::List {
            items: (0..n)
                .map(|i| fresh_core::text_property::TextPropertyEntry::text(format!("row {i}")))
                .collect::<Vec<_>>()
                .into(),
            item_specs: Vec::new().into(),
            item_keys: (0..n).map(|i| format!("k{i}")).collect::<Vec<_>>().into(),
            selected_index: 0,
            visible_rows: Some(4),
            focusable: true,
            type_ahead: false,
            key: Some("lst".into()),
        }
    }

    /// A list the plugin left the host to size — the `visible_rows: None`
    /// branch, which is the only one where the collector and the tree can
    /// disagree (an explicit count wins unconditionally in both).
    fn auto_list(n: usize) -> WidgetSpec {
        match list_of(n) {
            WidgetSpec::List {
                items,
                item_specs,
                item_keys,
                selected_index,
                focusable,
                type_ahead,
                key,
                ..
            } => WidgetSpec::List {
                items,
                item_specs,
                item_keys,
                selected_index,
                visible_rows: None,
                focusable,
                type_ahead,
                key,
            },
            other => other,
        }
    }

    fn mount_list_panel(
        editor: &mut Editor,
        panel_key: &crate::widgets::PanelKey,
        buffer_id: crate::model::event::BufferId,
    ) {
        let spec = list_of(40);
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            buffer_id,
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
    }

    /// **The one window in a described panel the runtime still owns, reached
    /// by name.**
    ///
    /// The arena stands down for a described panel and that is right for every
    /// scrolling surface but this one: a `Text`'s candidate list is windowed
    /// by `completion_popup` out of `completion_scroll_offset`, which the
    /// plugin's `SetCompletions` writes and no viewport can hold. So the tree
    /// hit-tests the float it placed and says which widget the notch was on,
    /// and this is the end that moves it — the same `on_wheel` the arena would
    /// have called, reached by a key instead of by a rectangle.
    #[test]
    fn a_named_widget_takes_a_wheel_the_arena_would_have_declined() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let buffer = crate::app::PanelSlot::Dock.buffer_id();
        let spec = WidgetSpec::Text {
            value: "he".into(),
            cursor_byte: 2,
            focused: true,
            label: String::new(),
            placeholder: None,
            rows: 1,
            field_width: 20,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 3,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("field".into()),
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "field", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            buffer,
            spec.clone(),
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        // Candidates never come from the spec — the plugin pushes them — so
        // this is the state a `SetCompletions` leaves behind, seeded the way
        // that applier seeds it on a field nobody has typed in.
        let panel = editor
            .widget_registry
            .get_mut(&panel_key)
            .expect("the panel");
        crate::widgets::kinds::text::ensure_text_state(&spec, "field", panel);
        match panel.instance_states.get_mut("field") {
            Some(crate::widgets::WidgetInstanceState::Text { completions, .. }) => {
                *completions = (0..9).map(|i| format!("cand{i}").into()).collect();
            }
            other => panic!("a text instance state, got {other:?}"),
        }

        assert!(
            editor.wheel_widget_by_key(&panel_key, "field", 3),
            "the field takes the notch its open list is under"
        );
        let scroll = match editor
            .widget_registry
            .get(&panel_key)
            .and_then(|p| p.instance_states.get("field"))
        {
            Some(crate::widgets::WidgetInstanceState::Text {
                completion_scroll_offset,
                completion_navigated,
                ..
            }) => {
                assert!(
                    *completion_navigated,
                    "scrolling is stepping into the list: Enter now accepts a row"
                );
                *completion_scroll_offset
            }
            other => panic!("a text instance state, got {other:?}"),
        };
        assert_eq!(scroll, 3, "three rows, the notch the caller was handed");

        // A key that names nothing is not an error and moves nothing — the
        // tree can outlive a spec the plugin has already replaced.
        assert!(!editor.wheel_widget_by_key(&panel_key, "gone", 3));
        assert!(!editor.wheel_widget_by_key(&panel_key, "", 3));
    }

    /// **Where the tree has no ring, the arena is still the one that works.**
    ///
    /// **Blurring a panel moves the tree's focus out of it, and the key
    /// context follows.** The focus fact has one writer, and the tree is its
    /// projection: while the dock holds the keyboard, its focused widget is
    /// marked and the focus chain reads as `Dock`; when the host blurs it
    /// (`blur_floating_panel`, the dive), the dock stops marking, the active
    /// pane's content is the mark, and the next key is routed over a tree
    /// that says so — `get_key_context` reads `Normal`, so a typed character
    /// reaches the buffer and `Ctrl+P` opens the editor's palette. Before
    /// this, focus stayed on the blurred dock's widget (it was still there,
    /// still focusable) and every key after a dive resolved in the `Dock`
    /// context and died.
    #[test]
    fn blurring_a_panel_moves_the_trees_focus_to_the_pane_behind_it() {
        use crate::input::keybindings::KeyContext;
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        mount_list_panel(
            &mut editor,
            &panel_key,
            crate::app::PanelSlot::Dock.buffer_id(),
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Dock);
        let focused = editor
            .shell_ui
            .as_ref()
            .and_then(|ui| ui.focused())
            .and_then(|e| editor.shell_ui.as_ref().unwrap().key_of(e));
        assert_eq!(
            focused,
            Some(crate::view::shell::widgets::widget_focus_key("lst")),
            "the dock's focused widget holds the tree's focus"
        );

        editor.blur_floating_panel(crate::app::PanelSlot::Dock);
        assert!(
            editor.shell_description_stale,
            "a focus write marks the tree stale"
        );
        // The context is read off a tree laid out after the write.
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
        let focused = editor
            .shell_ui
            .as_ref()
            .and_then(|ui| ui.focused())
            .and_then(|e| editor.shell_ui.as_ref().unwrap().key_of(e));
        let active = editor
            .active_window()
            .buffers
            .splits()
            .map(|(m, _)| m.active_split())
            .expect("a pane");
        assert_eq!(
            focused,
            Some(crate::view::shell::splits::content_key(active)),
            "the active pane's content is where focus rests"
        );
        assert!(editor.editor_base_owns_keyboard());

        // And a frame that changes nothing leaves it there.
        frame_the_shell(&mut editor);
        let focused = editor
            .shell_ui
            .as_ref()
            .and_then(|ui| ui.focused())
            .and_then(|e| editor.shell_ui.as_ref().unwrap().key_of(e));
        assert_eq!(
            focused,
            Some(crate::view::shell::splits::content_key(active))
        );
    }

    /// **A workspace created from a modal over the dock keeps the keyboard.**
    ///
    /// A centred panel mounting over a focused dock blurs it, and when the
    /// panel closes the host hands the keyboard back to the dock widget that
    /// opened it (R2) — a Cancel is back where it started. A submit that
    /// goes somewhere else says so: the Orchestrator's New-Workspace form
    /// closes and then blurs the dock (`showDockUnfocused`) so the workspace
    /// it just created takes the keys. Plugin commands run in order, so that
    /// blur lands after the give-back and wins. (The bug this guards: every
    /// key after the submit resolved in the `Dock` context and died, so a
    /// file opened in the new workspace never took the keyboard.)
    ///
    /// Gated on `plugins`: it mounts and unmounts the modal through the
    /// plugin command path (`handle_plugin_command`), which only exists
    /// when the plugin runtime is compiled in.
    #[cfg(feature = "plugins")]
    #[test]
    fn a_modal_that_blurred_the_dock_leaves_the_keyboard_with_the_editor() {
        use crate::input::keybindings::KeyContext;
        let (mut editor, _t) = make_editor();
        let dock_key = crate::widgets::PanelKey::new("test-plugin", 1);
        mount_list_panel(
            &mut editor,
            &dock_key,
            crate::app::PanelSlot::Dock.buffer_id(),
        );
        editor.dock = Some(dock_panel(dock_key.clone()));
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Dock);

        // The form: a centred modal, which blurs the dock as it mounts.
        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::MountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 2,
                spec: list_of(3),
                width_pct: 60,
                height_pct: 60,
                as_dock: false,
                focus_marker: false,
                label_align: Default::default(),
                title: None,
                closable: false,
                start_blurred: false,
                mode: None,
            })
            .unwrap();
        frame_the_shell(&mut editor);
        assert!(
            !editor.is_dock_focused(),
            "mounting a centred modal takes the keyboard from the dock"
        );

        // Submitting it closes the form — the host gives the dock its
        // keyboard back — and then blurs the dock, as the plugin does when
        // it moves into the workspace it made.
        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::UnmountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 2,
            })
            .unwrap();
        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::FloatingPanelControl {
                plugin: "test-plugin".to_string(),
                panel_id: 1,
                op: "blur".to_string(),
                arg: 0.0,
            })
            .unwrap();
        frame_the_shell(&mut editor);
        assert!(!editor.is_dock_focused(), "the dock is blurred");
        assert_eq!(
            editor.get_key_context(),
            KeyContext::Normal,
            "the keyboard is the editor's, not the blurred dock's"
        );
    }

    /// **A panel the tree does not hold advances along the tree's ring
    /// anyway.** A mounted but unfocused panel has no keyboard layer, so
    /// `Ui::move_focus` is not the move — but its interior is described, its
    /// wrappers are registered, and `Ui::next_in` walks them in the same
    /// order Tab would. The panel's focus *fact* advances along that ring;
    /// there is no second ring walked over the spec.
    #[test]
    fn a_panel_the_tree_does_not_hold_advances_along_the_trees_ring() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        assert_eq!(
            out.tabbable,
            vec!["one".to_string(), "two".to_string()],
            "the arena's ring, from the same `box_meta` the tree's is built from"
        );
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some("one"),
            "the render clamps focus onto the first tabbable"
        );
        // In the dock's slot, unfocused: the tree describes the interior
        // and its ring, and does not hold the panel's focus.
        let mut dock = dock_panel(panel_key.clone());
        dock.focused = false;
        editor.dock = Some(dock);
        frame_the_shell(&mut editor);

        editor.handle_widget_focus_advance(&panel_key, 1);
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some("two"),
            "the fact advanced along the tree's ring"
        );
        editor.handle_widget_focus_advance(&panel_key, -1);
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some("one"),
            "and back"
        );
    }

    /// **And where the tree does hold it, the tree is the one that moves.**
    ///
    /// The same panel, mounted in the dock slot and given a frame, so the
    /// keyboard layer names its interior and focus settles on a widget inside
    /// it. A plugin's `FocusAdvance` now moves *the tree's* focus and the
    /// registry's key follows as the mirror it is meant to be — where before,
    /// the arena wrote the key and the tree's focus stayed where it was, so
    /// the user's next Tab started from the widget they had already left.
    #[test]
    fn a_panel_the_tree_holds_advances_on_the_trees_ring() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);

        let scope =
            crate::view::shell::panel::interior_key(crate::view::shell::widgets::Slot::Dock);
        let ui = editor.shell_ui.as_ref().expect("the tree");
        let el = ui
            .find_by_key(&scope)
            .expect("the interior names the scope");
        assert!(ui.has_focus_within(el), "and the frame settled focus in it");
        let before = ui.focused();

        editor.handle_widget_focus_advance(&panel_key, 1);

        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_ne!(ui.focused(), before, "the tree's focus is what moved");
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some("two"),
            "and the registry's key mirrors it"
        );
    }

    /// **A described panel's window is the tree's, and the spec answers only
    /// when there is no tree.**
    ///
    /// The collector and the reconciler used to resolve the same auto-sized
    /// list two different ways — the collector took the panel's row budget
    /// and subtracted what its fill pass measured the siblings to
    /// occupy, the tree gives the node its `.flex(1)` share of what layout
    /// actually had — and until S5 the handlers were driven by the first even
    /// on a surface the second had drawn. The paint's record is gone; what is
    /// left to check is that the tree's window is the one read, and that the
    /// spec's legacy fallback is what answers before a layout exists.
    #[test]
    fn a_described_panels_window_is_the_trees_not_the_specs() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("hdr"), auto_list(40)],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec.clone(),
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);

        let widget = crate::widgets::find_widget_by_key(&spec, "lst")
            .cloned()
            .expect("the list is in the spec");

        let vp = editor.widget_viewport(&panel_key, &widget, "lst");
        let tree = editor
            .shell_ui
            .as_ref()
            .expect("the tree")
            .item_window_in(
                editor
                    .shell_ui
                    .as_ref()
                    .unwrap()
                    .find_by_key(&crate::view::shell::panel::interior_key(
                        crate::view::shell::widgets::Slot::Dock,
                    ))
                    .expect("the dock's interior"),
                &fresh_ui::Key::Str("lst".into()),
            )
            .expect("the list's own viewport published its window");
        assert_eq!(
            (vp.items, vp.rows),
            (tree.0.h as u32, tree.1 as u32),
            "the window is the one the reconciler laid out"
        );
        let legacy = fresh_core::api::LEGACY_VISIBLE_ROWS_FALLBACK;
        assert_ne!(
            vp.items, legacy,
            "and not the spec's fallback: got {}",
            vp.items
        );

        // The same panel with no tree: nothing has laid the list out, and
        // the spec's fallback is the only answer there is.
        editor.shell_ui = None;
        let vp = editor.widget_viewport(&panel_key, &widget, "lst");
        assert_eq!((vp.items, vp.rows), (legacy, legacy), "the spec's window");
    }

    // ---- the markdown document view -----------------------------------

    /// A markdown document as the prose column of a dock panel: long enough
    /// to wrap into several rows at the dock's width.
    fn prose_spec(key: Option<&str>) -> WidgetSpec {
        WidgetSpec::Text {
            value: "The quick brown fox jumps over the lazy dog while the five boxing \
                    wizards jump quickly and vexed nymphs blow jugs of fun at dusk."
                .into(),
            cursor_byte: -1,
            focused: false,
            label: String::new(),
            placeholder: None,
            rows: 4,
            field_width: 0,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: true,
            markdown: true,
            combo: false,
            key: key.map(str::to_string),
        }
    }

    /// A key as the router hands one over, spelled the way a binding is
    /// (`crate::keys`'s syntax: `S-Down` is Shift and the arrow).
    fn keyseq(s: &str) -> crate::input::keybindings::KeySeq {
        crate::input::keybindings::KeySeq::parse(s, None).expect("a key spelling")
    }

    /// Mount a prose panel in the dock **with no collector output at all** —
    /// the state the description needs is seeded by `resolve_panel`, not by
    /// a render — and lay the frame out once.
    fn mount_prose_panel(editor: &mut Editor, key: &crate::widgets::PanelKey, spec: WidgetSpec) {
        let focus = match &spec {
            WidgetSpec::Text { key: Some(k), .. } => k.clone(),
            _ => String::new(),
        };
        editor.widget_registry.mount(
            key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            Default::default(),
            focus,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(key.clone()));
        editor.rerender_widget_panel(key);
        frame_the_shell(editor);
    }

    fn prose_rows(
        editor: &mut Editor,
        key: &crate::widgets::PanelKey,
    ) -> (String, Vec<fresh_ui::render::prim::Row>) {
        let mut ui = editor.shell_ui.take().expect("a laid-out tree");
        let out = editor.panel_subtree_root(&ui, key).and_then(|root| {
            ui.text_rows_in(root, &crate::view::shell::widgets::prose_run_key("prose"))
        });
        editor.shell_ui = Some(ui);
        out.expect("the prose run's rows")
    }

    fn prose_editor(
        editor: &Editor,
        key: &crate::widgets::PanelKey,
    ) -> crate::primitives::text_edit::TextEdit {
        prose_editor_of(editor, key, "prose")
    }

    fn prose_editor_of(
        editor: &Editor,
        key: &crate::widgets::PanelKey,
        widget: &str,
    ) -> crate::primitives::text_edit::TextEdit {
        match editor
            .widget_registry
            .get(key)
            .and_then(|p| p.instance_states.get(widget))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => editor.clone(),
            other => panic!("expected the prose's Text state, got {other:?}"),
        }
    }

    fn prose_rect(editor: &Editor) -> ratatui::layout::Rect {
        let ui = editor.shell_ui.as_ref().expect("a laid-out tree");
        crate::view::shell::rect_of(
            ui,
            &crate::view::shell::widgets::prose_run_key("prose"),
            ratatui::layout::Rect::new(0, 0, 80, 24),
        )
        .expect("the prose run has a rectangle")
    }

    /// **The document's state holds the document.** No renderer ran; the
    /// `TextEdit` the caret and Copy address is the rendered document — one
    /// string, the same bytes at every width — and the tree wrapped it.
    #[test]
    fn a_markdown_documents_state_holds_the_document_not_its_reflow() {
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("tour", 1);
        mount_prose_panel(&mut editor, &key, prose_spec(Some("prose")));
        let ink = editor.markdown_ink();
        let doc = crate::widgets::kinds::text::markdown_document(
            match prose_spec(None) {
                WidgetSpec::Text { value, .. } => value,
                _ => unreachable!(),
            }
            .as_str(),
            Some(ink.ctx()),
        )
        .text;
        assert_eq!(
            prose_editor(&editor, &key).value(),
            doc.trim_end_matches('\n'),
            "the state is the document — no newline the wrap put there"
        );
        let (whole, rows) = prose_rows(&mut editor, &key);
        assert_eq!(
            whole,
            prose_editor(&editor, &key).value(),
            "and the run shows that string"
        );
        assert!(
            rows.len() >= 3,
            "wrapped into rows at the dock's width: {}",
            rows.len()
        );
    }

    /// **A growing text box pages by the height layout gave it.** The box
    /// states two rows and grows to eight with its text; PageDown moved the
    /// caret by the spec's `rows - 1`, one line, where the box showed eight.
    #[test]
    fn a_growing_text_box_pages_by_its_laid_out_height() {
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("notes", 1);
        let value = (0..30)
            .map(|i| format!("line {i}"))
            .collect::<Vec<_>>()
            .join("\n");
        let spec = WidgetSpec::Text {
            value,
            cursor_byte: 0,
            focused: true,
            label: String::new(),
            placeholder: None,
            rows: 2,
            field_width: 0,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 2,
            max_rows: 8,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("notes".into()),
        };
        mount_prose_panel(&mut editor, &key, spec);
        let line = |editor: &Editor| {
            let e = prose_editor_of(editor, &key, "notes");
            e.value()[..e.flat_cursor_byte()].matches('\n').count()
        };

        editor.handle_widget_key(&key, &keyseq("PageDown"));
        assert_eq!(line(&editor), 7, "a page is the eight rows shown, less one");
        frame_the_shell(&mut editor);
        editor.handle_widget_key(&key, &keyseq("PageUp"));
        assert_eq!(line(&editor), 0);
    }

    /// **`Up`/`Down`/`Home`/`End` move by rendered row, resolved host-side.**
    /// The kind never sees them: the host reads the rows the tree shaped and
    /// puts the caret on the byte one row down at the same column.
    #[test]
    fn keys_over_a_markdown_document_move_by_the_rows_the_wrap_made() {
        use fresh_ui::render::prim::byte_of;
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("tour", 1);
        mount_prose_panel(&mut editor, &key, prose_spec(Some("prose")));
        let (whole, rows) = prose_rows(&mut editor, &key);
        assert_eq!(prose_editor(&editor, &key).flat_cursor_byte(), 0);

        editor.handle_widget_key(&key, &keyseq("Down"));
        let one_down = byte_of(&rows, &whole, 1, 0).expect("row 1 col 0");
        assert_eq!(
            prose_editor(&editor, &key).flat_cursor_byte(),
            one_down,
            "Down: one rendered row"
        );
        assert!(one_down > 0 && one_down < whole.len());

        editor.handle_widget_key(&key, &keyseq("End"));
        assert_eq!(
            prose_editor(&editor, &key).flat_cursor_byte(),
            rows[1].src.end,
            "End: the row's last byte"
        );
        editor.handle_widget_key(&key, &keyseq("Home"));
        assert_eq!(
            prose_editor(&editor, &key).flat_cursor_byte(),
            rows[1].src.start,
            "Home: the row's first byte"
        );

        editor.handle_widget_key(&key, &keyseq("S-Down"));
        let two_down = byte_of(&rows, &whole, 2, 0).expect("row 2 col 0");
        let e = prose_editor(&editor, &key);
        assert_eq!(e.flat_cursor_byte(), two_down);
        assert_eq!(
            e.selection_flat_range(),
            Some((rows[1].src.start, two_down)),
            "S-Down extends from the anchor"
        );

        editor.handle_widget_key(&key, &keyseq("Up"));
        editor.handle_widget_key(&key, &keyseq("Up"));
        let e = prose_editor(&editor, &key);
        assert_eq!(
            e.flat_cursor_byte(),
            0,
            "two rows up from row 2 is the start"
        );
        assert_eq!(
            e.selection_flat_range(),
            None,
            "a plain move drops the selection"
        );
    }

    /// **A press places the caret by the byte under the pointer, and the drag
    /// is the run's own capture.** No arena, no line number: `Event::text_byte`
    /// from the rows layout shaped, and the release ends it.
    #[test]
    fn a_press_on_the_prose_places_the_caret_by_byte_and_a_drag_selects() {
        use fresh_ui::render::prim::byte_of;
        use fresh_ui::{Input, Mods, MouseButton, Point};
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("tour", 1);
        mount_prose_panel(&mut editor, &key, prose_spec(Some("prose")));
        let (whole, rows) = prose_rows(&mut editor, &key);
        let r = prose_rect(&editor);

        editor.shell_dispatch(Input::press(
            Point::new(r.x as i32, r.y as i32 + 1),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert_eq!(
            prose_editor(&editor, &key).flat_cursor_byte(),
            rows[1].src.start,
            "a press on row 1's first cell"
        );
        assert!(editor.prose_drag.is_some(), "the press is live");

        editor.shell_dispatch(Input::Move {
            pos: Point::new(r.x as i32 + 3, r.y as i32 + 2),
            mods: Mods::NONE,
        });
        let to = byte_of(&rows, &whole, 2, 3).expect("row 2 col 3");
        assert_eq!(
            prose_editor(&editor, &key).selection_flat_range(),
            Some((rows[1].src.start, to)),
            "the drag extends the selection to the byte under the pointer"
        );

        // Off the run is one of its two ends, and which one is where the
        // pointer went: dragging up past the first row selects *back* to the
        // start. Reading "no byte" as the document's end alone turned that
        // into a forward selection to the far end of the text.
        editor.shell_dispatch(Input::Move {
            pos: Point::new(r.x as i32 + 3, r.y as i32 - 2),
            mods: Mods::NONE,
        });
        assert_eq!(
            prose_editor(&editor, &key).selection_flat_range(),
            Some((0, rows[1].src.start)),
            "a drag above the run reaches the start, not the end"
        );
        editor.shell_dispatch(Input::Move {
            pos: Point::new(r.x as i32 + 3, r.y as i32 + 2),
            mods: Mods::NONE,
        });

        editor.shell_dispatch(Input::release(
            Point::new(r.x as i32 + 3, r.y as i32 + 2),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(editor.prose_drag.is_none(), "the release ends it");
        assert_eq!(
            prose_editor(&editor, &key).selection_flat_range(),
            Some((rows[1].src.start, to)),
            "and the selection stands"
        );
    }

    /// **A widget in a *pane-mounted* panel can be focused.**
    ///
    /// The code tour mounts its prose in a pane, and the fact that focuses a
    /// widget resolved its panel through a slot match that had every slot but
    /// that one — so the focus never moved there: no caret was painted (the
    /// markdown arm gates on it) and every key handler that asks what is
    /// focused declined, including the rendered-row moves. It asks the one
    /// resolver now, the same one the press itself uses.
    #[test]
    fn a_focus_fact_from_a_pane_reaches_its_panel() {
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("tour", 1);
        // Mounted on the buffer a pane is showing, which is what makes this
        // panel the pane's rather than a slot's.
        let buffer = editor.active_buffer();
        editor.widget_registry.mount(
            key.clone(),
            buffer,
            prose_spec(Some("prose")),
            Default::default(),
            String::new(),
            true,
            false,
            false,
        );
        let slot = editor
            .described_slot_of_panel(&key)
            .expect("the pane's slot");
        assert!(
            matches!(slot, crate::view::shell::widgets::Slot::Pane(_)),
            "the panel is the pane's: {slot:?}"
        );
        editor.apply_shell_messages(
            vec![crate::view::shell::msg::UiMsg::Ui(
                crate::view::shell::msg::UiFact::WidgetFocus {
                    slot,
                    widget: "prose".into(),
                },
            )],
            Default::default(),
        );
        assert_eq!(
            editor.widget_registry.focus_key(&key),
            Some("prose"),
            "the focus landed on the widget the fact named"
        );
    }

    /// **A caret placed by byte lands on the row the wrap put it on, after a
    /// width change.** The caret is a byte of the document; which row that is
    /// changes with the width, and the tree — not a second wrap — answers.
    #[test]
    fn the_caret_lands_on_the_row_the_wrap_put_it_on_after_a_width_change() {
        use fresh_ui::render::prim::cell_of;
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("tour", 1);
        mount_prose_panel(&mut editor, &key, prose_spec(Some("prose")));
        let (whole, narrow) = prose_rows(&mut editor, &key);
        assert!(narrow.len() >= 4);
        let byte = narrow[2].src.start + 2;
        editor.move_prose_caret(&key, "prose", byte, false);
        frame_the_shell(&mut editor);
        assert_eq!(
            cell_of(&narrow, &whole, byte).0,
            2,
            "on row 2 at the narrow width"
        );

        // Widen the dock: the same bytes wrap into fewer rows.
        editor.set_dock_width_cols(60);
        editor.shell_description_stale = true;
        let dock = ratatui::layout::Rect::new(0, 0, 60, 24);
        let chrome = ratatui::layout::Rect::new(60, 0, 20, 24);
        let shell = editor.shell_frame((Some(dock), chrome));
        editor.lay_out_shell_tree(shell, fresh_ui::Size::new(80, 24));

        let (whole2, wide) = prose_rows(&mut editor, &key);
        assert_eq!(whole2, whole, "the same string");
        assert!(
            wide.len() < narrow.len(),
            "fewer rows: {} < {}",
            wide.len(),
            narrow.len()
        );
        let row = cell_of(&wide, &whole2, byte).0;
        assert!(row < 2, "the byte moved up to row {row}");

        // And the caret is painted there: a one-byte wash on that row, inside
        // the run's rectangle.
        let r = prose_rect(&editor);
        let ui = editor.shell_ui.as_ref().unwrap();
        let washes: Vec<_> = ui
            .spec()
            .items
            .iter()
            .filter(|i| matches!(i.draw, fresh_ui::Draw::Wash))
            .filter(|i| i.rect.x >= r.x as i32 && i.rect.x < (r.x + r.width) as i32)
            .map(|i| i.rect.y - r.y as i32)
            .collect();
        assert_eq!(
            washes,
            vec![row as i32],
            "the caret wash is on the wrap's row"
        );
    }

    /// **A keyless document is a wrapped run and nothing else** — the welcome
    /// screen's code sample: no state to seed, no caret, no gesture, and a key
    /// aimed at the panel has nothing to move.
    #[test]
    fn a_keyless_markdown_document_is_a_wrapped_run_and_nothing_else() {
        let (mut editor, _t) = make_editor();
        let key = crate::widgets::PanelKey::new("welcome", 1);
        mount_prose_panel(&mut editor, &key, prose_spec(None));
        let panel = editor.widget_registry.get(&key).expect("the panel");
        assert!(
            panel.instance_states.is_empty(),
            "nothing to seed without a key"
        );
        let ui = editor.shell_ui.as_ref().unwrap();
        assert!(ui
            .find_by_key(&crate::view::shell::widgets::prose_run_key("prose"))
            .is_none());
        editor.handle_widget_key(&key, &keyseq("Down"));
        assert!(editor
            .widget_registry
            .get(&key)
            .unwrap()
            .instance_states
            .is_empty());
    }

    #[test]
    fn a_described_panel_resolves_instead_of_rendering() {
        let (mut editor, _t) = make_editor();
        let described = crate::widgets::PanelKey::new("test-plugin", 1);
        let plain = crate::widgets::PanelKey::new("test-plugin", 2);
        let plain_buffer = crate::model::event::BufferId(9_999);
        mount_list_panel(
            &mut editor,
            &described,
            crate::app::PanelSlot::Dock.buffer_id(),
        );
        mount_list_panel(&mut editor, &plain, plain_buffer);
        editor.dock = Some(dock_panel(described.clone()));
        // A selection the plugin's spec does not carry — the state a
        // re-render must not lose.
        editor
            .widget_registry
            .get_mut(&described)
            .expect("the panel")
            .instance_states
            .insert(
                "lst".to_string(),
                crate::widgets::WidgetInstanceState::List { selected_index: 7 },
            );

        editor.rerender_widget_panel(&described);

        let panel = editor.widget_registry.get(&described).expect("the panel");
        assert_eq!(panel.focus_key, "lst", "the focus clamp still ran");
        assert!(
            matches!(
                panel.instance_states.get("lst"),
                Some(crate::widgets::WidgetInstanceState::List { selected_index: 7 })
            ),
            "and the state was carried, not re-seeded from the spec"
        );

        // The same panel outside a slot is a pane's, and a pane's panel is
        // described too — there is no mounted panel the tree does not lay
        // out, so no re-render runs the collector.
        editor.rerender_widget_panel(&plain);
        let panel = editor.widget_registry.get(&plain).expect("the panel");
        assert_eq!(
            panel.focus_key, "lst",
            "a pane-mounted panel is the tree's as well"
        );
    }

    /// **A panel dies with the buffer it paints into.**
    ///
    /// Closing the tab is the reader's move, not the plugin's, and nothing
    /// joined the editor-level registry to the window's buffer map: the panel
    /// stayed mounted over a buffer that had been freed, and every later
    /// sweep over the registry — a resize re-renders every panel key — failed
    /// against it with `Buffer not found`, once per resize, for the rest of
    /// the session.
    #[test]
    fn closing_a_buffer_unmounts_the_panels_mounted_into_it() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("welcome_screen", 1);
        let buffer = editor.active_buffer();
        mount_list_panel(&mut editor, &panel_key, buffer);
        assert!(
            editor.widget_registry.get(&panel_key).is_some(),
            "mounted to begin with"
        );

        editor
            .close_buffer(buffer)
            .expect("an unmodified buffer closes");

        assert!(
            editor.widget_registry.get(&panel_key).is_none(),
            "the panel went with its buffer"
        );
    }

    /// **A widget nothing has laid out falls back to the spec, and a `Tree`
    /// divides.**
    ///
    /// The frame between a mount and the first layout: no element, no paint.
    /// A row budget is not an item count for a tree of bordered cards — the
    /// dock's card view is four rows a node — and reporting one as the other
    /// pages it four times too far on the first key after a mount.
    #[test]
    fn an_unlaid_out_widget_takes_the_specs_window_in_the_specs_own_units() {
        use crate::widgets::kinds::Viewport;
        let cards = WidgetSpec::Tree {
            nodes: Vec::new().into(),
            item_keys: Vec::new().into(),
            selected_index: 0,
            visible_rows: Some(12),
            key: Some("t".into()),
            expanded_keys: Vec::new(),
            checkable: false,
            indent_cols: 2,
            item_height: 2,
            card_borders: true,
            toggle_on_click: false,
            wheel_step: None,
            columns: Vec::new(),
        };
        assert_eq!(
            Viewport::from_spec(&cards),
            Viewport {
                rows: 12,
                items: 3,
                cols: 0,
            },
            "twelve rows of four-row cards is three cards"
        );
        let lines = match cards.clone() {
            WidgetSpec::Tree {
                nodes,
                item_keys,
                selected_index,
                visible_rows,
                key,
                expanded_keys,
                checkable,
                indent_cols,
                ..
            } => WidgetSpec::Tree {
                nodes,
                item_keys,
                selected_index,
                visible_rows,
                key,
                expanded_keys,
                checkable,
                indent_cols,
                item_height: 1,
                card_borders: false,
                toggle_on_click: false,
                wheel_step: None,
                columns: Vec::new(),
            },
            other => other,
        };
        assert_eq!(
            Viewport::from_spec(&lines),
            Viewport {
                rows: 12,
                items: 12,
                cols: 0,
            },
            "and a single-line tree's rows are its nodes"
        );
    }

    /// **The mirror's other direction: a focus the host decides moves the
    /// tree's.**
    ///
    /// Not every focus move is a traversal. A plugin's `setFocusKey`, the
    /// dock's `/` landing on its filter, a kind's own focus effect — all of
    /// them write the registry through `set_panel_focus_and_notify`, and
    /// `apply_autofocus` cannot settle any of them, because it leaves focus
    /// alone once it is inside the scope. Left there, the panel painted its
    /// marker on the widget the registry named while the next Tab moved from
    /// the one the tree still held: the dock's create dropdown closed back
    /// onto the session list and three Tabs from it landed one stop past the
    /// section header they were aimed at.
    #[test]
    fn a_focus_the_host_decides_moves_the_trees_focus_too() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);

        let ui = editor.shell_ui.as_ref().expect("the tree");
        let one = ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("one"));
        assert_eq!(ui.focused(), one, "the frame settled on the first widget");

        editor.set_panel_focus_and_notify(&panel_key, "two".to_string());
        assert!(
            editor.shell_description_stale,
            "a decision the tree has not seen makes the description stale"
        );
        frame_the_shell(&mut editor);

        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("two")),
            "the frame carried the host's write, so the next Tab starts here"
        );
        assert!(!editor.shell_description_stale, "and the frame cleared it");
    }

    /// **The tree's own move stands until a decision says otherwise.**
    ///
    /// A Tab moves the tree's focus; the registry learns of it through the
    /// `WidgetFocus` echo at the next drain, and until then the description
    /// still marks the widget focus *left*. That stale mark is not a
    /// decision — it has not moved — so the frame that carries it changes
    /// nothing. This is what separates "the mark moved" from "the mark
    /// disagrees with focus", and it is the property the library's fourth
    /// autofocus case is built on.
    #[test]
    fn the_trees_own_move_is_not_undone_by_a_stale_mark() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);

        // The ring moves on its own, and the echo is deliberately not
        // drained: the registry still says "one".
        let ui = editor.shell_ui.as_mut().expect("the tree");
        assert!(ui.move_focus(fresh_ui::FocusDir::Next));
        let two = ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("two"));
        assert_eq!(ui.focused(), two);
        let _undrained = ui.take_messages();
        assert_eq!(editor.widget_registry.focus_key(&panel_key), Some("one"));

        frame_the_shell(&mut editor);
        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            two,
            "a mark that has not moved does not pull focus back"
        );
    }

    /// **A decision on a panel the tree is not focused in lands when the
    /// panel is entered.** The registry's key is the only record of where
    /// focus will land; the tree cannot write a fact about a subtree it is
    /// not in, and does not try.
    #[test]
    fn a_decision_on_an_unfocused_panel_lands_when_it_is_entered() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        let mut dock = dock_panel(panel_key.clone());
        dock.focused = false;
        editor.dock = Some(dock);
        frame_the_shell(&mut editor);

        editor.set_panel_focus_and_notify(&panel_key, "two".to_string());
        frame_the_shell(&mut editor);
        assert_eq!(editor.widget_registry.focus_key(&panel_key), Some("two"));

        editor.dock.as_mut().expect("the dock").focused = true;
        frame_the_shell(&mut editor);
        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("two")),
            "entering the panel lands on the fact, not on the first control"
        );
    }

    /// **`autoFocusFirst: false` with nothing focused is a resting state the
    /// tree's entry landing must not overwrite.** The description marks
    /// nothing, so the tree rests on the scope's own element and the
    /// `WidgetFocus` echo has nothing to say.
    #[test]
    fn an_empty_focus_the_panel_asked_for_is_not_reseeded_by_entry() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", false, None);
        assert_eq!(out.focus_key, "", "nothing seeded");
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            false,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);
        editor.apply_settled_shell_messages();
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some(""),
            "the tree's landing did not name a widget the panel did not"
        );
    }

    /// **Two decisions in one batch resolve the second from the first.** A
    /// host focus write and a Tab with no frame between them: the Tab must
    /// move from where the write put focus, not from where the tree last
    /// saw it. `shell_dispatch` lays the tree out before routing when the
    /// description is stale, which is the rule that keeps this true.
    #[test]
    fn a_tab_in_the_same_batch_as_a_focus_write_moves_from_the_written_focus() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("one"), button("two"), button("three")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);
        editor.apply_settled_shell_messages();

        editor.set_panel_focus_and_notify(&panel_key, "two".to_string());
        // The tree hands a panel's Tab to the runtime (the focused control
        // answers it first), which reads the key the entry point recorded —
        // `handle_key` sets it before it dispatches.
        editor.shell_key_event = Some(crossterm::event::KeyEvent::new(
            crossterm::event::KeyCode::Tab,
            crossterm::event::KeyModifiers::NONE,
        ));
        let tab = fresh_ui::Input::Key(fresh_ui::KeyPress::new(fresh_ui::KeyCode::Tab));
        editor.shell_dispatch(tab);
        assert_eq!(
            editor.widget_registry.focus_key(&panel_key),
            Some("three"),
            "the Tab started from the written focus"
        );
        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("three"))
        );
    }

    /// **A focus onto a widget the spec has only just grown (#3137).**
    ///
    /// The dock's "Move to Folder…" dropdown is two plugin writes: a spec
    /// carrying the option rows, then `setFocusKey` onto the first of them.
    /// Both are applied before the frame that describes either, so the
    /// imperative half of the focus mirror asked the tree for an element the
    /// tree could not have yet and quietly did nothing. The tree kept the
    /// focus the dropdown was supposed to take, and its `FocusGained` fact
    /// then wrote *that* back over the registry — so ↓ was routed to the
    /// session list underneath, which dismissed the popup, moved the
    /// selection and live-switched the workspace.
    ///
    /// The description carries the move; the frame that builds the element
    /// is the frame that lands on it, and nothing is held or replayed.
    #[test]
    fn a_focus_onto_a_widget_the_next_frame_builds_lands_on_that_frame() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        // Rendering a spec into the registry exactly as mount/update do.
        let render = |spec: &WidgetSpec, prev_focus: &str| {
            crate::widgets::resolve_panel(spec, &Default::default(), prev_focus, true, None)
        };
        // The dock before the dropdown: a list, and nothing else to focus.
        let closed = WidgetSpec::Col {
            children: vec![button("sessions")],
            key: None,
        };
        let out = render(&closed, "");
        editor.widget_registry.mount(
            panel_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            closed,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(panel_key.clone()));
        frame_the_shell(&mut editor);
        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("sessions")),
            "the frame settled on the list, which is all there was"
        );

        // The dropdown opens: the spec grows an option row, and the plugin
        // hands it the keyboard. Both land before the next frame.
        let open = WidgetSpec::Col {
            children: vec![
                button("sessions"),
                WidgetSpec::Overlay {
                    child: Box::new(WidgetSpec::Col {
                        children: vec![button("menu-pick:move:root")],
                        key: None,
                    }),
                    key: Some("move-menu".into()),
                },
            ],
            key: None,
        };
        let out = render(&open, "sessions");
        editor
            .widget_registry
            .update(&panel_key, open, out.instance_states, out.focus_key)
            .expect("the panel is mounted");
        editor.set_panel_focus_and_notify(&panel_key, "menu-pick:move:root".to_string());

        // The tree cannot carry it yet — the option row is not in the frame
        // that is currently built. Nothing is held: the description marks
        // the row, and the frame that builds it is the one that lands there.
        assert!(editor.shell_description_stale);

        frame_the_shell(&mut editor);

        let ui = editor.shell_ui.as_ref().expect("the tree");
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&crate::view::shell::widgets::widget_focus_key(
                "menu-pick:move:root"
            )),
            "the dropdown owns the keyboard, so ↑/↓ drive it and not the list"
        );
    }

    /// **A panel closing over a focused dock gives the keyboard back to the
    /// dock widget that opened it — by the tree's own rule.**
    ///
    /// The dock keeps its keyboard layer while a centred panel is up; the
    /// panel's layer is above it, so the tree's focus moves into the panel and
    /// the dock is told it is covered (a `blur`). When the panel goes, the
    /// dock's layer is the keyboard's again and the tree settles on the widget
    /// the dock's description marks — the one that had focus. Nothing on the
    /// editor remembers an opener.
    #[cfg(feature = "plugins")]
    #[test]
    fn closing_a_panel_over_the_dock_returns_focus_to_the_widget_that_opened_it() {
        let (mut editor, _t) = make_editor();
        let dock_key = crate::widgets::PanelKey::new("test-plugin", 1);
        let spec = WidgetSpec::Col {
            children: vec![button("list"), button("menu")],
            key: None,
        };
        let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
        editor.widget_registry.mount(
            dock_key.clone(),
            crate::app::PanelSlot::Dock.buffer_id(),
            spec,
            out.instance_states,
            out.focus_key,
            true,
            false,
            false,
        );
        editor.dock = Some(dock_panel(dock_key.clone()));
        editor.set_panel_focus_and_notify(&dock_key, "menu".to_string());
        frame_the_shell(&mut editor);
        editor.apply_settled_shell_messages();
        let menu = |e: &Editor| {
            let ui = e.shell_ui.as_ref().expect("the tree");
            (
                ui.focused(),
                ui.find_by_key(&crate::view::shell::widgets::widget_focus_key("menu")),
            )
        };
        let (at, want) = menu(&editor);
        assert_eq!(at, want, "the Menu button has the keyboard");

        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::MountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 2,
                spec: list_of(3),
                width_pct: 60,
                height_pct: 60,
                as_dock: false,
                focus_marker: false,
                label_align: Default::default(),
                title: None,
                closable: false,
                start_blurred: false,
                mode: None,
            })
            .unwrap();
        frame_the_shell(&mut editor);
        editor.apply_settled_shell_messages();
        assert!(
            editor.dock.as_ref().is_some_and(|d| d.focused),
            "the dock keeps its layer under the panel"
        );
        assert!(!editor.is_dock_focused(), "the panel has the keyboard");
        assert!(editor.dock_covered, "and the dock was told it is covered");

        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::UnmountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 2,
            })
            .unwrap();
        frame_the_shell(&mut editor);
        editor.apply_settled_shell_messages();
        let (at, want) = menu(&editor);
        assert_eq!(
            at, want,
            "focus is back on the widget that opened the panel"
        );
        assert!(editor.is_dock_focused());
        assert!(
            !editor.dock_covered,
            "and the dock was told it has the keyboard back"
        );
        assert_eq!(editor.widget_registry.focus_key(&dock_key), Some("menu"));
    }

    /// The items `Arc` of the `List` keyed `lst` in a spec.
    #[cfg(feature = "plugins")]
    fn list_items(spec: &WidgetSpec) -> Arc<Vec<fresh_core::text_property::TextPropertyEntry>> {
        match crate::widgets::find_widget_by_key(spec, "lst") {
            Some(WidgetSpec::List { items, .. }) => items.clone(),
            _ => panic!("no list"),
        }
    }

    /// **A frame describes a panel from a handle on its storage, never a
    /// copy of it.**
    ///
    /// `panel_interior` used to deep-clone the panel's whole spec on every
    /// frame, and the `List` arm cloned every item again for its row builder,
    /// so a still panel cost O(items) twice per frame before one row was on
    /// screen. Now two frames with nothing changed describe the *same*
    /// allocation, the drawn list holds the owner's items rather than a copy,
    /// and a mutation — which edits copy-on-write — is what produces a new
    /// one. (The mutation is a plugin's, so the test needs the feature.)
    #[cfg(feature = "plugins")]
    #[test]
    fn a_still_panel_is_described_from_its_storage_not_a_copy() {
        let (mut editor, _t) = make_editor();
        let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
        mount_list_panel(
            &mut editor,
            &panel_key,
            crate::app::PanelSlot::Dock.buffer_id(),
        );
        editor.dock = Some(dock_panel(panel_key.clone()));

        frame_the_shell(&mut editor);
        let first = editor
            .panel_interior(crate::app::PanelSlot::Dock)
            .expect("the dock's interior")
            .spec;
        frame_the_shell(&mut editor);
        let second = editor
            .panel_interior(crate::app::PanelSlot::Dock)
            .expect("the dock's interior")
            .spec;
        assert!(
            std::rc::Rc::ptr_eq(&first, &second),
            "two frames with no mutation describe the same spec allocation"
        );
        assert!(
            std::rc::Rc::ptr_eq(
                &first,
                &editor.widget_registry.get(&panel_key).unwrap().spec
            ),
            "and it is the registry's own, not a copy of it"
        );
        let items = list_items(&second);
        // The registry's spec, the two interiors above and the laid-out
        // tree's row builder: the list's rows are read out of the owner's
        // collection, not a clone of it.
        drop((first, second));
        assert!(
            Arc::strong_count(&items) >= 3,
            "the drawn list holds the owner's items (count {})",
            Arc::strong_count(&items)
        );

        // A mutation is what makes a new allocation, and only for what it
        // touched's path: the old handle keeps the old rows.
        let before = editor.widget_registry.get(&panel_key).unwrap().spec.clone();
        editor.handle_widget_mutate(
            &panel_key,
            fresh_core::api::WidgetMutation::SetItems {
                widget_key: "lst".into(),
                items: vec![fresh_core::text_property::TextPropertyEntry::text("only")],
                item_keys: vec!["only".into()],
            },
        );
        let after = editor.widget_registry.get(&panel_key).unwrap().spec.clone();
        assert!(
            !std::rc::Rc::ptr_eq(&before, &after),
            "a mutation under a held handle writes a new spec"
        );
        assert_eq!(
            list_items(&before).len(),
            40,
            "the held frame's rows are untouched"
        );
        assert_eq!(list_items(&after).len(), 1);
        frame_the_shell(&mut editor);
        let third = editor
            .panel_interior(crate::app::PanelSlot::Dock)
            .unwrap()
            .spec;
        assert!(
            std::rc::Rc::ptr_eq(&third, &after),
            "and the next frame describes it"
        );
    }

    /// A tree of `groups` folders, each holding `per` leaves, keyed `tr`.
    /// Its only user reads debug-only counters, so it is gated the same way.
    #[cfg(all(feature = "plugins", debug_assertions))]
    fn big_tree(groups: usize, per: usize, cards: bool) -> WidgetSpec {
        let node = |t: String, depth: u32, has_children: bool| fresh_core::api::TreeNode {
            text: fresh_core::text_property::TextPropertyEntry::text(t),
            depth,
            has_children,
            flush: false,
            draggable: false,
            checked: None,
            extra_lines: Vec::new(),
            window_anchor: None,
            cells: Vec::new(),
            action: None,
        };
        let mut nodes = Vec::new();
        let mut keys = Vec::new();
        for g in 0..groups {
            nodes.push(node(format!("group {g}"), 0, true));
            keys.push(format!("g{g}"));
            for l in 0..per {
                nodes.push(node(format!("leaf {g}.{l}"), 1, false));
                keys.push(format!("g{g}/l{l}"));
            }
        }
        WidgetSpec::Tree {
            nodes: nodes.into(),
            item_keys: keys.into(),
            selected_index: 0,
            visible_rows: None,
            key: Some("tr".into()),
            // Every group open: a thousand visible nodes, a window of rows.
            expanded_keys: (0..groups).map(|g| format!("g{g}")).collect(),
            checkable: false,
            indent_cols: 2,
            item_height: 1,
            card_borders: cards,
            toggle_on_click: false,
            wheel_step: None,
            columns: Vec::new(),
        }
    }

    /// **A still plugin collection costs nothing per frame.**
    ///
    /// The drawn tree walked every node (`collect_visible_tree_indices`) and
    /// rebuilt every row in its window on every frame, and a list rebuilt its
    /// window, whether or not anything had changed. Now the projection is
    /// the owner's, kept until the collections or the expansion change, and
    /// each subtree is built under a memo on everything it reads — so a
    /// frame with nothing new walks nothing and builds no row, a selection
    /// move rebuilds the window but not the projection, and an expansion
    /// change is what walks the tree again.
    #[cfg(all(feature = "plugins", debug_assertions))]
    #[test]
    fn a_still_collection_is_projected_and_built_once() {
        use crate::view::shell::widgets::collection_stats;
        use fresh_core::api::WidgetMutation;
        for (what, spec) in [
            ("a plain tree", big_tree(100, 9, false)),
            ("a card tree", big_tree(100, 9, true)),
            ("a list", list_of(1000)),
        ] {
            let (mut editor, _t) = make_editor();
            let panel_key = crate::widgets::PanelKey::new("test-plugin", 1);
            let out = crate::widgets::resolve_panel(&spec, &Default::default(), "", true, None);
            editor.widget_registry.mount(
                panel_key.clone(),
                crate::app::PanelSlot::Dock.buffer_id(),
                spec.clone(),
                out.instance_states,
                out.focus_key,
                true,
                false,
                false,
            );
            editor.dock = Some(dock_panel(panel_key.clone()));
            let is_tree = matches!(spec, WidgetSpec::Tree { .. });
            let widget = if is_tree { "tr" } else { "lst" };

            collection_stats::take();
            frame_the_shell(&mut editor);
            let first = collection_stats::take();
            frame_the_shell(&mut editor);
            frame_the_shell(&mut editor);
            let still = collection_stats::take();
            eprintln!("{what}: first frame {first:?}, two still frames {still:?}");
            assert_eq!(
                first.projections,
                u32::from(is_tree),
                "{what}: one walk to start"
            );
            assert!(first.rows > 0, "{what}: the first frame builds its window");
            // A card tree too: it is windowed in cells over its projection,
            // and builds the blocks that overlap the window.
            assert!(
                first.rows < 200,
                "{what}: a window's worth of rows, not the collection ({})",
                first.rows
            );
            assert_eq!(
                still,
                collection_stats::Counts::default(),
                "{what}: two still frames walk nothing and build no row"
            );

            // The selection moves: the window's rows are built again (their
            // state changed), the projection is not.
            editor.handle_widget_mutate(
                &panel_key,
                WidgetMutation::SetSelectedIndex {
                    widget_key: widget.into(),
                    index: 3,
                },
            );
            frame_the_shell(&mut editor);
            let moved = collection_stats::take();
            eprintln!("{what}: after a selection move {moved:?}");
            assert_eq!(
                moved.projections, 0,
                "{what}: a selection is not an expansion"
            );
            assert!(moved.rows > 0, "{what}: the moved selection is redrawn");

            if is_tree {
                // Folding a group is an expansion change: one walk.
                editor.handle_widget_mutate(
                    &panel_key,
                    WidgetMutation::SetExpandedKeys {
                        widget_key: "tr".into(),
                        keys: vec!["g1".into()],
                    },
                );
                frame_the_shell(&mut editor);
                let folded = collection_stats::take();
                eprintln!("{what}: after an expansion change {folded:?}");
                assert_eq!(folded.projections, 1, "{what}: the expansion changed");
                frame_the_shell(&mut editor);
                assert_eq!(
                    collection_stats::take(),
                    collection_stats::Counts::default(),
                    "{what}: and is still again after"
                );
            }
        }
    }

    /// A palette of `n` commands, with the one at `long_at` named far
    /// longer than the rest.
    fn palette(n: usize, long_at: usize) -> crate::view::prompt::Prompt {
        use crate::input::commands::Suggestion;
        let suggestions = (0..n)
            .map(|i| {
                let name = match i == long_at {
                    true => format!("command {i} {}", "with a very long name ".repeat(3)),
                    false => format!("command {i}"),
                };
                Suggestion::new(format!("cmd{i}"), name).with_keybinding(Some("Ctrl+K".into()))
            })
            .collect();
        crate::view::prompt::Prompt::with_suggestions(
            "Command: ".into(),
            crate::view::prompt::PromptType::QuickOpen,
            suggestions,
        )
    }

    /// **A thousand-command palette converts the rows it shows, not the
    /// list.** The description used to map every suggestion into a
    /// `SuggestionRow` on every frame; now it holds the prompt's own list and
    /// the list's layout reader converts the rows in its window.
    #[cfg(debug_assertions)]
    #[test]
    fn a_long_palette_converts_only_its_window() {
        use crate::view::shell::prompt::stats;
        let (mut editor, _t) = make_editor();
        editor.active_window_mut().prompt = Some(palette(1000, usize::MAX));
        stats::take();
        frame_the_shell(&mut editor);
        let first = stats::take();
        frame_the_shell(&mut editor);
        let next = stats::take();
        eprintln!("palette of 1000: {first} rows converted, then {next}");
        assert!(first > 0, "the window's rows are converted");
        assert!(
            first <= 30 && next <= 30,
            "a window's worth, not the list: {first}, then {next}"
        );
    }

    /// **The name column is as wide as the longest name on screen *this*
    /// frame.** It was measured over the window the previous layout had
    /// settled, read back off the tree — so on the frame the selection jumped
    /// to a long name, the column was still sized for the rows it left.
    #[test]
    fn the_name_column_fits_the_rows_on_screen_in_the_same_frame() {
        let (mut editor, _t) = make_editor();
        editor.active_window_mut().prompt = Some(palette(1000, 500));
        frame_the_shell(&mut editor);
        let name_width = |editor: &Editor, i: usize| {
            let ui = editor.shell_ui.as_ref().expect("a laid-out shell");
            let id = ui
                .find_by_key(&crate::view::shell::prompt::name_key(&format!("cmd{i}")))
                .unwrap_or_else(|| panic!("row {i}'s name is on screen"));
            ui.rect_of(id).w
        };
        let short = name_width(&editor, 0);

        // Jump to the long name: the list reveals it in this frame's layout,
        // and its column is measured over the rows that layout shows.
        editor
            .active_window_mut()
            .prompt
            .as_mut()
            .unwrap()
            .select_suggestion(Some(500));
        frame_the_shell(&mut editor);
        let long = name_width(&editor, 500);
        // Wider than the short rows' column, on the frame the long name
        // arrived — how much wider is the row's to decide (the description
        // yields first), but a column sized from the rows the window left
        // would still be the short rows' width.
        assert!(
            long > short,
            "the long name's column grows on the frame it arrives ({long}, the short rows had \
             {short})"
        );
    }

    /// **A thousand-entry directory formats the entries it shows, not the
    /// directory.** The description used to format every entry's size and
    /// date and the list then copied the lot (`rows.to_vec()`); now the list
    /// holds the model's listing and formats the rows in its window.
    #[cfg(debug_assertions)]
    #[test]
    fn a_large_directory_formats_only_its_window() {
        use crate::model::filesystem::{DirEntry, EntryType};
        use crate::view::shell::file_browser::stats;
        let (mut editor, t) = make_editor();
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(crate::model::filesystem::StdFileSystem);
        let dir = t.path().to_path_buf();
        let mut state = crate::app::file_open::FileOpenState::new(dir.clone(), false, fs);
        state.set_entries(
            (0..1000)
                .map(|i| {
                    DirEntry::new(
                        dir.as_path()
                            .as_host()
                            .under(PathStyle::host())
                            .join_name(std::ffi::OsStr::new(&format!("f{i:04}.txt"))),
                        format!("f{i:04}.txt"),
                        EntryType::File,
                    )
                })
                .collect(),
        );
        let w = editor.active_window_mut();
        w.file_open_state = Some(state);
        w.prompt = Some(crate::view::prompt::Prompt::new(
            "Open: ".into(),
            crate::view::prompt::PromptType::OpenFile,
        ));
        stats::take();
        frame_the_shell(&mut editor);
        let first = stats::take();
        frame_the_shell(&mut editor);
        let next = stats::take();
        eprintln!("directory of 1000: {first} entries formatted, then {next}");
        assert!(first > 0, "the window's entries are formatted");
        assert!(
            first <= 40 && next <= 40,
            "a window's worth, not the directory: {first}, then {next}"
        );
    }
}
