//! The buffer split grid as host regions — the load-bearing `Host` leaves.
//!
//! This is the seam the whole migration stands on: the text pipeline keeps its
//! existing logic and is reached from the fold, given a rectangle and a cell
//! buffer. The split renderer already paints into an arbitrary `Buffer` at an
//! arbitrary `Rect`, so nothing in it changes.
//!
//! What this file exists to prove is the **borrow**. Painting a pane needs
//! `WindowBuffers::with_all_mut`'s disjoint split — `(&mut buffers, &mut
//! SplitManager, &mut view_states)` — plus config and theme off the editor.
//! The open question was whether that can be assembled *inside a fold
//! callback*, while the display list being folded is borrowed from the `Ui`.
//! It can, on one condition: the `Ui` must not live on the `Editor`. See
//! `fold`'s module documentation. [`with_grid`] is that assembly, and the only
//! copy of it.
//!
//! **The body is no longer one leaf.** It was: a single `Host` spanning the
//! whole grid, which the split renderer filled with every pane at once by
//! laying them out a second time from `SplitManager`. Each pane is its own
//! `Host` now, and the fold hands each the rectangle layout gave it — so the
//! rectangle a pane is painted at and the rectangle it is clicked at are the
//! same rectangle rather than two that agree. What is left to the body's own
//! leaf is what belongs to no pane: the pass they share, and the separators
//! between them.

use crate::app::types::PointerDrag;

/// An explorer row held by the pointer.
///
/// Same shape as [`WidgetDrag`] and for the same reason: the press builds it
/// whole and the release takes it, because whether the gesture was a drag or a
/// click is only known when it ends.
#[derive(Debug, Clone)]
pub(crate) struct ExplorerDrag {
    /// The row the press lifted, as the press named it.
    pub index: usize,
    pub segment: Option<std::path::PathBuf>,
    /// The drag has been over a directory other than the one it started in.
    /// Until it has, the release has nothing left to do — the press that
    /// started it already selected and opened.
    pub strayed: bool,
    /// The directory a drop would land in, as last reported by a row.
    pub target: Option<std::path::PathBuf>,
    /// The entry of the row the pointer was last over — where a move preview
    /// opens its empty rows, so the rows above the pointer stay put.
    pub over: Option<std::path::PathBuf>,
    /// The press landed on a directory, so a release in the same place has an
    /// expand or collapse to do. Deferred because expanding re-lays out every
    /// row below it, and doing that under a pointer that is still down slides
    /// a different row beneath the drag — see `explorer_row_pressed`.
    pub pending_toggle: bool,
}

/// A draggable tree row held by the pointer (`TreeNode::draggable`).
///
/// **The press builds it whole, and the release takes it** — the rules of
/// `docs/internal/retained-mode-ui.md`, *A drag's state is the gesture's*.
/// The row took the pointer with `fresh_ui::Event::start_drag`, so the tree
/// routes the release back to it and tells the row under the pointer; this is
/// what the drag has to remember in between.
#[derive(Debug, Clone)]
pub(crate) struct WidgetDrag {
    pub slot: crate::view::shell::widgets::Slot,
    /// The press, whole: what a release back on its own row delivers as the
    /// click it was.
    pub press: crate::widgets::WidgetEvent,
    pub byte: Option<usize>,
    pub clicks: u8,
    /// The drag has been over another row. Back on its own row, the release
    /// is a drag given up rather than a click — and from the first stray on,
    /// the plugin hears where the drag is (`drag`, then `dragend`), so a
    /// plain click never flashes a drag's styling.
    pub strayed: bool,
    /// The row the drag is over.
    pub target: Option<String>,
    /// The row the plugin was last told the drag is over. Told once per
    /// pointer event ([`crate::app::Editor::flush_widget_drag`]), so the
    /// leave from one row and the enter on the next — one move — reach it as
    /// the one change they are, not as "off every row" and then the row.
    pub announced: Option<String>,
    /// The pointer is on a move preview's empty row, which stands for where
    /// the drag already was ([`Self::announced`]) — whatever order the leave
    /// from that row and the enter on this one arrived in.
    pub on_preview_row: bool,
}

impl WidgetDrag {
    /// The press this drag began with, as the click a release back on it
    /// turns out to have been.
    fn into_click(self) -> crate::view::shell::msg::UiFact {
        crate::view::shell::msg::UiFact::WidgetHit {
            slot: self.slot,
            event: self.press,
            byte: self.byte,
            clicks: self.clicks,
        }
    }
}

impl crate::app::Editor {
    /// Tell the plugin where the held drag is, if that changed since it was
    /// last told: `drag`, `{ key, target }` — the row lifted and the row under
    /// the pointer (`null` off every row). What a drop there would do is the
    /// plugin's to show. Called once a pointer event's facts are all applied.
    pub(crate) fn flush_widget_drag(&mut self) {
        self.flush_board_motion();
        let Some(d) = self.widget_drag.as_mut() else {
            return;
        };
        if !d.strayed || d.on_preview_row || d.target == d.announced {
            return;
        }
        d.announced = d.target.clone();
        let d = d.clone();
        let payload = serde_json::json!({ "key": row_key(&d.press), "target": d.target });
        self.fire_drag_event(&d, "drag", payload);
    }

    /// The tree's drag is over: forget the held row, and tell the plugin the
    /// drag it heard about has ended (`dragend`), dropped or not.
    fn end_widget_drag(&mut self) {
        // A board card let go anywhere but on its board goes back.
        self.board_cancel();
        let Some(d) = self.widget_drag.take() else {
            return;
        };
        if d.strayed {
            let payload = serde_json::json!({ "key": row_key(&d.press) });
            self.fire_drag_event(&d, "dragend", payload);
        }
    }

    /// Tell the tree's plugin something about the drag — `drag`, `drop`,
    /// `dragend` — **as an event, not as a click.** A click is delivered
    /// through `deliver_widget_hit`, which moves the panel's focus onto the
    /// widget and marks the payload `via: "click"`; a drag passing over a row
    /// is neither, and routing it that way pulled the keyboard off the dock's
    /// search field the moment a drag strayed.
    fn fire_drag_event(&self, d: &WidgetDrag, event_type: &str, payload: serde_json::Value) {
        if let Some(panel_key) = self.panel_key_of_slot(&d.slot) {
            self.fire_widget_event(
                &panel_key,
                d.press.owner().to_string(),
                event_type.to_string(),
                payload,
            );
        }
    }

    /// Whether `event` is a row of the tree the held drag was lifted from.
    /// Rows of another tree can take drops too, but not this drag's.
    fn in_dragged_tree(
        &self,
        slot: crate::view::shell::widgets::Slot,
        event: &crate::widgets::WidgetEvent,
    ) -> bool {
        self.widget_drag
            .as_ref()
            .is_some_and(|d| d.slot == slot && d.press.widget_key == event.widget_key)
    }
}

/// The row a tree event names: its `key` in the payload.
fn row_key(ev: &crate::widgets::WidgetEvent) -> Option<&str> {
    ev.payload.get("key").and_then(|v| v.as_str())
}
use crate::view::settings::surface::SettingsSurface as _;
use std::collections::HashSet;

use ratatui::buffer::Buffer;
use ratatui::layout::Rect;
use ratatui::style::Style;

use crate::app::Editor;
use crate::model::event::LeafId;
use crate::view::shell::geometry::PaneRects;
use crate::view::shell::splits::PaneChrome;
use crate::view::ui::split_rendering::{
    content_pass, paint_leaf, prepare_content, reconcile_panes, ContentPass, FrameFacts,
    PaneContent, Stores,
};
use crate::view::ui::{EditorRenderConfig, RenderStyle};

use crate::view::shell::frame::HostTarget;

/// Per-frame facts the split renderer needs that are not borrows.
///
/// `paint_host` takes a region and a rectangle and nothing else — which is
/// right, because a host painter is reached from a display list and a display
/// list carries geometry, not the editor's hover state. So `render` resolves
/// this once, before the reconcile, and every pass of the frame reads it.
#[derive(Clone, Copy, Debug, Default)]
pub struct BodyState {
    pub lsp_waiting: bool,
    /// The active pane shows no caret: another surface owns the keyboard
    /// (the explorer, the dock, a prompt, a live terminal) or a modal is up.
    /// Read by the content pass, which settles a caret only when this is
    /// false — so the pane's leaf places none.
    pub hide_cursor: bool,
}

/// What one dispatch into the shell's tree did.
///
/// Two answers, because the walk behind this one needs both. **Claimed** is
/// whether the tree took the event, and it is reported by the library rather
/// than inferred: a modal swallows a key without producing a message, and a
/// dismissal closes a menu while leaving the right-click available to open
/// the next one. **Changed** is whether anything moved as a result, which is
/// what asks for the repaint — and the two differ exactly where hover lives.
/// What the *event* knows, for the handlers that need more than the message.
///
/// Two facts that only exist while one pointer event is being dispatched, and
/// that a `UiMsg` deliberately does not carry: a message says what happened,
/// not where the pointer was or what the frame looked like a moment before it.
/// They were fields on the `Editor` — written at the top of `shell_dispatch`
/// and read inside a handler reached from its own message loop — which is a
/// local threaded through a `&mut self` boundary, and reads at any other time
/// as durable editor state that anyone may consult.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct EventFacts {
    /// What the menu bar was showing when this event *arrived*, before any
    /// message — including the layer's own dismissal — was applied. A toggle
    /// needs it: by the time a press is handled the menu is already shut, so
    /// asking then always answers "not open" and reopens what the press was
    /// meant to close.
    pub menu_open_before: Option<usize>,
    /// Where the pointer was. A `UiFact::Hover` carries *what* is under the
    /// pointer and not where, and the hover reactions anchor tooltips to the
    /// cell.
    pub at: (u16, u16),
}

#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Dispatched {
    /// The tree took the event: nothing behind it should act on it.
    pub claimed: bool,
    /// The tree changed something, so the frame is stale.
    pub changed: bool,
    /// What applying the event's messages reported back.
    pub applied: Applied,
}

/// What the host learned while applying one event's messages, for the
/// caller that routed the event.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Applied {
    /// A wheel notch reached a live terminal whose child takes the mouse,
    /// and was forwarded to it. The child scrolls by its own rule, one report
    /// per notch, so the notch's remaining lines are not walked: a replay
    /// would forward it again. See `Editor::arm_wheel_walk`.
    pub wheel_forwarded: bool,
    /// A wheel notch moved a window that takes a notch whole (a tree with
    /// `wheel_step`): it moved its own amount for the notch's first line,
    /// so the notch's remaining lines are not walked either.
    pub wheel_whole: bool,
}

impl Applied {
    /// Whether the notch this event carried is spent, so its remaining
    /// lines must not be walked. See `Editor::arm_wheel_walk`.
    pub fn notch_spent(&self) -> bool {
        self.wheel_forwarded || self.wheel_whole
    }
}

/// The split grid's painter, for the length of one fold.
///
/// **Frame-scoped, and that is the point.** `paint_host` carries a target and
/// a rectangle and nothing else — a display list is geometry, not the
/// editor's hover state — so whatever a painter needs beyond those two has to
/// travel some other way. When the `Editor` was the painter that way was
/// fields on the `Editor`, and the pile was already three deep before the
/// grid needed two more: the pass every pane shares, and the sink they all
/// append to.
///
/// A painter that lives exactly as long as the fold has somewhere better to
/// put them. `render` builds one, folds with it, and takes the rectangles off
/// it — and the two facts that are genuinely per-frame stop being state the
/// editor carries between frames.
pub struct BodyPainter<'a> {
    editor: &'a mut Editor,
    /// The window whose grid this paints: the active window for the frame,
    /// an embedded window for the tree an embed lays out (`paint_embed`).
    window: fresh_core::WindowId,
    state: BodyState,
    /// What every pane in this frame shares, resolved when the fold reaches
    /// the body and read by each pane's `Host` after it.
    ///
    /// The body's `Host` is the panes' ancestor, so the display list puts it
    /// first; a pane reached without it would be a tree that mounted a pane
    /// outside the body.
    pass: Option<ContentPass>,
    /// What each pane's text pass laid out, taken by the pane's paint.
    contents: std::collections::HashMap<LeafId, PaneContent>,
    /// The frame's width, for the theme runs recorded in [`Self::finish`].
    screen_width: u16,
    /// What the shell's description of this same grid says each pane has.
    ///
    /// Resolved when the frame was built — this painter is the other half of
    /// that frame, not a second opinion about it. Held here rather than
    /// cloned inside [`with_grid`], because the fold calls that once *per
    /// pane*: a clone in there is a copy of the whole map for every pane on
    /// screen, every frame.
    pane_chrome: std::collections::HashMap<LeafId, PaneChrome>,
    /// Painting into an embed's own buffer, copied into the frame elsewhere
    /// afterwards: terminal images are drawn into the cells (half blocks),
    /// since pieces recorded for the outer terminal would be at the buffer's
    /// coordinates, not the frame's.
    embed: bool,
    /// The splits whose active buffer is a terminal shown in read-only
    /// scrollback. Gathered once per frame, for the same reason.
    scrollback: HashSet<LeafId>,
    /// The panes the shell tree describes instead of painting — a buffer
    /// holding a mounted plugin panel the adapter covers. Gathered here for
    /// the same reason as the two above, and read by
    /// [`crate::view::ui::split_rendering::orchestration::paint_leaf`] to skip
    /// the text pass. See `FrameFacts::described_panes`.
    described_panes: HashSet<LeafId>,
    /// Where the frame put every pane, read off the tree `render` just laid
    /// out — the same tree whose display list this painter is folded over.
    ///
    /// The body's pass used to ask the split manager for this, which laid
    /// the grid out a second time in a scratch `Ui<()>`; a pane's box came
    /// from that grid and its `Host` rect from the tree, and only a parity
    /// test said the two agreed. Now there is one answer, and [`Self::pane`]
    /// asserts the fold's rect is it.
    rects: PaneRects,
    /// The grid as [`reconcile_body`] prepared it for this frame, taken by
    /// [`Self::prepare`] so the panes are prepared once per frame — preparing
    /// them again would resize a buffer group's inner panels back to their
    /// panel rects after the reconcile sized them to their content rects,
    /// and the text pass would wrap at a width nobody placed for.
    prepared: Option<PreparedGrid>,
}

/// What [`reconcile_body`] prepared: the frame's panes, in paint order — and,
/// once [`content_body`] has run, what each pane's text pass laid out.
pub struct PreparedGrid {
    pass: ContentPass,
    contents: std::collections::HashMap<LeafId, PaneContent>,
}

impl<'a> BodyPainter<'a> {
    pub fn new(
        editor: &'a mut Editor,
        window: fresh_core::WindowId,
        state: BodyState,
        pane_chrome: std::collections::HashMap<LeafId, PaneChrome>,
        rects: PaneRects,
        prepared: Option<PreparedGrid>,
    ) -> Self {
        let (scrollback, described_panes) = frame_pane_sets(editor, window);
        Self {
            editor,
            window,
            state,
            pass: None,
            contents: Default::default(),
            screen_width: 0,
            pane_chrome,
            embed: false,
            scrollback,
            described_panes,
            rects,
            prepared,
        }
    }

    /// The painter of an embed ([`paint_embed`]).
    fn for_embed(mut self) -> Self {
        self.embed = true;
        self
    }

    /// Resolve what the panes share, once per frame, before the first pane
    /// is painted.
    ///
    /// The reconcile and the content pass prepared the grid for this frame;
    /// they run here only when nothing did (a caller that folds without
    /// reconciling), and then what they settled is settled on the leaves too.
    fn prepare(&mut self, screen_width: u16) {
        let state = self.state;
        let window = self.window;
        self.screen_width = screen_width;
        // The pass keeps its own copy: a `ContentPass` owns its rects.
        let rects = self.rects.clone();
        let prepared = self.prepared.take();
        let fresh = prepared.is_none();
        let prepared = with_grid(
            self.editor,
            window,
            state,
            screen_width,
            &self.pane_chrome,
            &self.described_panes,
            |facts, stores, mgr| {
                prepared.unwrap_or_else(|| {
                    // The panes at the boxes the tree placed them in —
                    // not a second layout of the grid.
                    let base_visible = mgr.visible_leaves();
                    let pass = prepare_content(
                        rects,
                        &base_visible,
                        mgr,
                        stores.split_view_states.as_deref_mut(),
                        facts.grouped_subtrees,
                    );
                    reconcile_panes(&pass, facts, stores);
                    let contents = content_pass(&pass, facts, stores);
                    PreparedGrid { pass, contents }
                })
            },
        );
        let Some(mut prepared) = prepared else {
            return;
        };
        if fresh {
            settle_views(self.editor, window, &mut prepared);
        }
        self.pass = Some(prepared.pass);
        self.contents = prepared.contents;
    }

    /// One pane, into the rectangle layout gave it.
    ///
    /// **The rectangle is the node's, not the split manager's.** They agree —
    /// the description and the model share `split_rect_ext`, and the parity
    /// tests in `view::shell::splits` are what says so — and where they agree
    /// there is no reason to keep two answers. The pointer half already
    /// routes by this same rectangle, so a pane painted at any other one
    /// would be a pane you cannot click.
    fn pane(&mut self, leaf: LeafId, rect: Rect, buf: &mut Buffer) {
        if self.pass.is_none() {
            self.prepare(buf.area.width);
        }
        let Some(pass) = self.pass.as_ref() else {
            return;
        };
        // A pane the tree mounts and the pass does not list: the window's
        // splits changed under the description. It paints nothing rather than
        // painting a stale leaf's buffer.
        let Some(pane) = pass.visible.iter().copied().find(|(_, id, ..)| *id == leaf) else {
            return;
        };
        // **The fold's rect is the content leaf's.** The pane's box and its
        // content slot are both read off the tree the leaf was placed in
        // (`PaneRects`), so they are one layout's two answers, and `paint_leaf`
        // takes the content slot from the same read rather than carving one of
        // its own. This says the fold agrees with what it will paint into.
        debug_assert_eq!(
            self.rects.content(leaf),
            Some(rect),
            "pane {leaf:?}: the fold's rect is not the content slot the tree placed"
        );
        if self.rects.pane(leaf).is_none() {
            return;
        }
        let state = self.state;
        let window = self.window;
        let contents = &mut self.contents;
        with_grid(
            self.editor,
            window,
            state,
            buf.area.width,
            &self.pane_chrome,
            &self.described_panes,
            |facts, stores, _mgr| {
                paint_leaf(buf, pane, facts, pass, stores, contents);
            },
        );
        // **The pane's paint ends with what the painter used to run over the
        // whole grid between the fold's two bands**: a live terminal's PTY
        // grid over the mirror the text pass drew, or — for text — the fade
        // at the pane's scrolled edges. Per pane, inside the host's callback,
        // so the fold is the frame's one paint (design §3.3).
        let (_, _, buffer_id, _) = pane;
        let live_terminal = !self.scrollback.contains(&leaf)
            && self
                .editor
                .windows
                .get(&window)
                .is_some_and(|w| w.is_terminal_buffer(buffer_id));
        let active = window == self.editor.active_window;
        if live_terminal {
            if let Some(win) = self.editor.windows.get(&window) {
                // The block cursor is the frame's, and the active window's:
                // an embed is not the input target.
                win.paint_terminal_grid(buf, leaf, buffer_id, rect, active, !self.embed);
            }
        } else {
            if active {
                // The fade is the frame's affordance for scrolling; an embed
                // does not scroll.
                shade_pane_edges(self.editor, leaf, buffer_id, rect, buf);
            }
            // After the fade: what the images record of the cells under
            // them is what the frame shows. A terminal in scroll-back shows
            // its program's images where their rows are in the view the text
            // pass just settled; any other buffer, the pictures plugins show
            // in it, over the blank lines the text pass laid out for them.
            if let Some(win) = self.editor.windows.get(&window) {
                if let Some(view) = win.pane_view(leaf) {
                    if win.is_terminal_buffer(buffer_id) {
                        win.paint_terminal_scrollback_images(
                            buf,
                            buffer_id,
                            rect,
                            &view.rows,
                            view.gutter_width,
                            !self.embed,
                        );
                    } else {
                        win.paint_buffer_images(
                            &self.editor.buffer_images,
                            buf,
                            leaf,
                            buffer_id,
                            rect,
                            &view,
                            !self.embed,
                        );
                    }
                }
            }
        }
    }
}

/// Shade the top and bottom rows of a text pane's content, so the text
/// meets the edge of its pane by fading out rather than being cut off
/// mid-line.
///
/// An edge shades only when there is something beyond it to trail off into.
/// At the top or bottom of a document the text simply ends, and dimming it
/// there says the opposite; a file that fits its pane gets no shading at all.
/// The same goes for an answer nobody has: an edge whose facts are missing is
/// left alone rather than shaded on a guess, because the guess is visible and
/// the restraint is not.
///
/// It also leaves alone the edge the caret is sitting in. The shading is an
/// affordance for reading, and dimming the line being edited trades that for
/// the one line the reader is certainly looking at. The band is suppressed
/// whole rather than the caret's own row: the ramp is two rows deep, and a
/// bright row in the middle of it reads as a fault rather than as an
/// exception.
///
/// Every fact here was settled for this frame before the paint — the
/// viewport's anchor, the pane's bar, and the rows and caret the text pass
/// left on the pane's handle — so deciding this costs no read of the buffer.
/// Above is the anchor's, which knows exactly. Below takes the bar's thumb,
/// but only when the bar is addressed in lines: on a file too large to count
/// lines on, the thumb is placed by a byte fraction and says nothing about
/// whether the last row is the last line. And a pass that drew fewer rows
/// than the pane holds has run out of document inside it, whatever the bar
/// rounds to.
fn shade_pane_edges(
    editor: &Editor,
    leaf: LeafId,
    buffer_id: fresh_core::BufferId,
    rect: Rect,
    buf: &mut Buffer,
) {
    /// Rows at each edge that are shaded, and how far the shading reaches:
    /// the row hard against the edge is painted a third of the way up from
    /// its background, the one inside it two thirds, and the third row in is
    /// fully painted.
    const EDGE_FADE_ROWS: u16 = 2;
    if !editor.config.editor.viewport_edge_fade || rect.width == 0 || rect.height == 0 {
        return;
    }
    let window = editor.active_window();
    let Some((_, view_states)) = window.buffers.splits() else {
        return;
    };
    let _ = buffer_id;
    let Some(view_state) = view_states.get(&leaf) else {
        return;
    };
    let pane = window.panes.get(&leaf);
    // What the text pass left on the pane: the rows it drew and the caret's
    // own cell, local to `rect` — so `caret.1` is this loop's `row`.
    let view = pane.map(|h| h.view());
    let rows_drawn = view.as_ref().map_or(0, |v| v.rows.len());
    let caret_row = view.as_ref().and_then(|v| v.caret).map(|(_, y)| y);
    drop(view);

    let below_the_bottom_row = match pane.and_then(|h| h.bar(fresh_ui::Axis::Vertical)) {
        // No bar: no extent to read, so nothing is known about what lies
        // below.
        None => false,
        // A file too large to count lines on. The thumb is one cell placed by
        // the offset's fraction of the bytes, which is not an answer to "is
        // the last row the last line".
        Some(f)
            if matches!(
                f.window,
                crate::view::shell::buffer_host::BarWindow::OneCell
            ) =>
        {
            false
        }
        Some(f) => f.thumb(rect.height).1 < rect.height,
    };
    // A pass that drew fewer rows than the pane holds ran out of document
    // inside it — the rest is `~` filler, which is painted separately and
    // leaves no row here. Exact where the thumb only rounds, and it can only
    // ever withdraw the shading.
    let content_below = below_the_bottom_row && rows_drawn >= rect.height as usize;
    let anchor = view_state.buffer_tab_state().viewport.anchor;
    let content_above = anchor.byte > 0 || anchor.row_offset != 0;

    // The band the caret is in is left alone, both of them if the pane is
    // shallow enough for its two bands to overlap.
    let caret_in_top = caret_row.is_some_and(|y| y < EDGE_FADE_ROWS);
    let caret_in_bottom =
        caret_row.is_some_and(|y| rect.height.saturating_sub(1).saturating_sub(y) < EDGE_FADE_ROWS);
    let shade_top = content_above && !caret_in_top;
    let shade_bottom = content_below && !caret_in_bottom;

    let editor_bg = editor.theme.read().unwrap().editor_bg;
    for row in 0..rect.height {
        let from_top = row;
        let from_bottom = rect.height - 1 - row;
        let in_top = shade_top && from_top < EDGE_FADE_ROWS;
        let in_bottom = shade_bottom && from_bottom < EDGE_FADE_ROWS;
        let distance = match (in_top, in_bottom) {
            (true, true) => from_top.min(from_bottom),
            (true, false) => from_top,
            (false, true) => from_bottom,
            (false, false) => continue,
        };
        let level = (distance + 1) as f32 / (EDGE_FADE_ROWS + 1) as f32;
        crate::view::animation::shade_row_toward_background(buf, rect, row, level, editor_bg);
    }
}

/// Settle what every pane's text pass laid out on the pane's leaf: the rows,
/// at the content rectangle they were laid out for, and the caret's cell —
/// what the leaf answers the byte under a cell from, and where it places the
/// display list's cursor (design §3.7.3, §3.7.4).
fn settle_views(editor: &mut Editor, window: fresh_core::WindowId, prepared: &mut PreparedGrid) {
    for (leaf, c) in prepared.contents.iter_mut() {
        let rect = c.rect;
        let rows = std::mem::take(&mut c.layout.view_line_mappings);
        // The gutter this pane drew, not the buffer's shared margin: two
        // panes on one buffer can draw two gutters (Markdown dual mode's
        // source and preview), and the shared margin holds whichever pane
        // reconciled last (#3877).
        let gutter_width = u16::try_from(c.layout.gutter_width).unwrap_or(u16::MAX);
        let caret = c
            .caret
            .map(|(x, y)| (x.saturating_sub(rect.x), y.saturating_sub(rect.y)));
        settle_pane_view(
            editor,
            window,
            *leaf,
            rect,
            rows,
            gutter_width,
            caret,
            c.caret_shown,
            c.caret_by_terminal,
        );
    }
    // **A pane the pass did not settle shows no caret.** Its handle keeps
    // the rows it last drew — a hidden sibling of a maximized pane comes
    // back with them — but a caret is this frame's answer or nobody's, so
    // the window's one caret cannot be read off a pane the frame did not
    // draw.
    let settled: Vec<LeafId> = prepared.contents.keys().copied().collect();
    if let Some(win) = editor.windows.get(&window) {
        win.clear_carets_except(&settled);
    }
    // **A scroll-synced partner takes the focused pane's column from this
    // layout,** not from the pre-frame placement (see
    // `sync_left_column_after_layout`).
    if editor
        .windows
        .get_mut(&window)
        .is_some_and(|win| win.sync_left_column_after_layout())
    {
        editor.frame_requested = true;
    }
}

/// Lay out every text pane of the frame about to be painted — see
/// `orchestration::content_pass`.
///
/// **After the reconcile and the plugin hooks, before the tree paints.** The
/// hooks decorate the lines the frame will draw, so the rows are formatted
/// after them; the tree paints after this, so the pane's leaf places the
/// caret this settled in the frame's own display list, and the fold draws
/// the cells from the same layout.
pub fn content_body(
    editor: &mut Editor,
    window: fresh_core::WindowId,
    state: BodyState,
    screen_width: u16,
    pane_chrome: &std::collections::HashMap<LeafId, PaneChrome>,
    prepared: &mut PreparedGrid,
) {
    let (_, described_panes) = frame_pane_sets(editor, window);
    let pass = &prepared.pass;
    let contents = with_grid(
        editor,
        window,
        state,
        screen_width,
        pane_chrome,
        &described_panes,
        |facts, stores, _| content_pass(pass, facts, stores),
    );
    prepared.contents = contents.unwrap_or_default();
    settle_views(editor, window, prepared);
}

/// Settle what a text pass drew for `pane` on the pane's leaf: the rows, at
/// the content rectangle they were drawn into, with the projection's other
/// inputs — the gutter width the pass drew, the compose-mode paper width, the
/// viewport's top byte — as they stand.
///
/// **The gutter width is the pass's, passed in.** It used to be read back
/// here from the buffer's shared `margins`, which every pane showing the
/// buffer writes while it is reconciled: with the buffer in two panes that
/// draw different gutters, the last one won, and a click in the other was
/// projected through the wrong gutter (#3877).
///
/// The one writer of a pane's view. The frame's content pass calls it per
/// pane of the window it laid out — the active window's at the frame's
/// rectangles, an embedded window's at the embed's own (`paint_embed`).
#[allow(clippy::too_many_arguments)]
pub(crate) fn settle_pane_view(
    editor: &mut Editor,
    window: fresh_core::WindowId,
    pane: LeafId,
    rect: Rect,
    rows: Vec<crate::app::types::ViewLineMapping>,
    gutter_width: u16,
    caret: Option<(u16, u16)>,
    caret_shown: bool,
    caret_by_terminal: bool,
) {
    let Some(win) = editor.windows.get_mut(&window) else {
        return;
    };
    let Some(buffer_id) = win.pane_buffer(pane) else {
        return;
    };
    let drawn_from = win
        .buffers
        .get(&buffer_id)
        .map(|s| (buffer_id, s.buffer.version()));
    let (compose_width, top_byte) = win
        .buffers
        .splits()
        .and_then(|(_, vs)| vs.get(&pane))
        .map(|vs| {
            (
                vs.buffer_tab_state().compose_width,
                vs.buffer_tab_state().viewport.top_byte(),
            )
        })
        .unwrap_or((None, 0));
    win.pane_handle_for(pane).settle(
        rect,
        rows,
        gutter_width,
        compose_width,
        top_byte,
        caret,
        caret_shown,
        caret_by_terminal,
        drawn_from,
    );
}

/// The two per-frame sets every pane's paint reads: the splits showing a
/// terminal in read-only scrollback, and the panes the tree describes instead
/// of painting. Gathered once per frame — a `paint_host` call is per pane.
///
/// The described set is the frame's: the active window's tree mounts the
/// plugin panels the editor holds, and an embedded window's grid is described
/// with none (`Editor::embed_grid`), so it describes no pane.
fn frame_pane_sets(
    editor: &Editor,
    window: fresh_core::WindowId,
) -> (HashSet<LeafId>, HashSet<LeafId>) {
    let scrollback = editor
        .windows
        .get(&window)
        .and_then(|win| {
            win.buffers.splits().map(|(_, vs_map)| {
                vs_map
                    .iter()
                    .filter(|(leaf, svs)| {
                        svs.shown_buffer()
                            .is_some_and(|b| win.split_terminal_scrollback(**leaf, b))
                    })
                    .map(|(leaf, _)| *leaf)
                    .collect()
            })
        })
        .unwrap_or_default();
    let described = match window == editor.active_window {
        true => editor.described_panes(),
        false => HashSet::new(),
    };
    (scrollback, described)
}

/// Reconcile every text pane of the frame about to be painted — see
/// `orchestration::reconcile`.
///
/// **Before the frame's paint, at the frame's rectangles.** `rects` is where
/// the tree just laid out put every pane, and each pane is settled at the
/// content rect the painter will format it into. `render` calls this once
/// the tree is laid out and before the `lines_changed` hooks, so everything
/// after it in the frame reads a settled viewport.
///
/// Returns the prepared grid for [`BodyPainter::new`], so the fold paints
/// the panes this reconciled rather than preparing them a second time.
pub fn reconcile_body(
    editor: &mut Editor,
    window: fresh_core::WindowId,
    state: BodyState,
    rects: &PaneRects,
    screen_width: u16,
    pane_chrome: &std::collections::HashMap<LeafId, PaneChrome>,
) -> Option<PreparedGrid> {
    let (_, described_panes) = frame_pane_sets(editor, window);
    let rects = rects.clone();
    let prepared = with_grid(
        editor,
        window,
        state,
        screen_width,
        pane_chrome,
        &described_panes,
        |facts, stores, mgr| {
            let base_visible = mgr.visible_leaves();
            let pass = prepare_content(
                rects,
                &base_visible,
                mgr,
                stores.split_view_states.as_deref_mut(),
                facts.grouped_subtrees,
            );
            // Where every pane's viewport stands before it is settled at the
            // frame's rectangle. The frame was described from this: a bar's
            // thumb states it (`Editor::settle_pane_bars`). A reconcile that
            // moves it — the pane resized, and the cursor had to be kept in
            // view — leaves the description a frame behind the paint, so
            // the frame that shows the move is asked for.
            let stand = |stores: &Stores<'_>| -> Vec<(LeafId, usize, usize)> {
                stores
                    .split_view_states
                    .as_deref()
                    .map(|vs| {
                        pass.visible
                            .iter()
                            .filter_map(|(_, leaf, ..)| {
                                let v = &vs.get(leaf)?.buffer_tab_state().viewport;
                                Some((*leaf, v.top_byte(), v.left_column))
                            })
                            .collect()
                    })
                    .unwrap_or_default()
            };
            let before = stand(stores);
            reconcile_panes(&pass, facts, stores);
            let moved = stand(stores) != before;
            (
                PreparedGrid {
                    pass,
                    contents: Default::default(),
                },
                moved,
            )
        },
    );
    let (prepared, moved) = prepared?;
    if moved {
        editor.frame_requested = true;
    }
    Some(prepared)
}

/// Assemble the grid's borrows off the editor and hand them to `f`.
///
/// **This is the borrow the whole seam rests on.** `f` runs inside
/// `WindowBuffers::with_all_mut`'s disjoint split — `(&mut buffers, &mut
/// SplitManager, &mut view_states)` — with the config and theme taken off the
/// editor around it, while the display list being folded is borrowed from a
/// `Ui` that does not live on the editor. It is assembled once per call
/// rather than once per frame because a `paint_host` call is where the
/// editor is in hand; there is no place between them to keep it.
#[allow(clippy::too_many_arguments)]
fn with_grid<R>(
    editor: &mut Editor,
    window: fresh_core::WindowId,
    state: BodyState,
    screen_width: u16,
    pane_chrome: &std::collections::HashMap<LeafId, PaneChrome>,
    described_panes: &HashSet<LeafId>,
    f: impl FnOnce(&FrameFacts<'_>, &mut Stores<'_>, &crate::view::split::SplitManager) -> R,
) -> Option<R> {
    // Built before the `&mut editor.windows` borrow below; it only borrows
    // `editor.config`, so the two coexist — as in `Editor::render`.
    let cfg = EditorRenderConfig::new(
        &editor.config.editor,
        editor.background_fade,
        editor.software_cursor_only,
        editor.linux_console,
    );
    let hardware_cursor = editor.session_mode || !editor.software_cursor_only;
    // Only the empty-workspace placeholder pane shows this, so the keymap is
    // consulted only on a frame that has one.
    let placeholder_hint = if editor
        .windows
        .get(&window)?
        .buffer_metadata
        .values()
        .any(|m| m.synthetic_placeholder)
    {
        crate::view::ui::split_rendering::placeholder_hint_text(&editor.keybindings.read().unwrap())
    } else {
        String::new()
    };

    let win = editor.windows.get_mut(&window)?;

    let metadata_ref = &win.buffer_metadata;
    let event_logs_mut = &mut win.event_logs;
    let grouped_ref = &win.grouped_subtrees;
    let composite_buffers_mut = &mut win.composite_buffers;
    let composite_view_states_mut = &mut win.composite_view_states;
    let cell_theme_map_mut = &mut win.chrome_layout.cell_theme_map;

    win.buffers.with_all_mut(|buffers_mut, mgr, vs_map| {
        // The theme read-guard lives only for the call.
        let theme_guard = editor.theme.read().unwrap();
        let facts = FrameFacts {
            style: RenderStyle {
                theme: &theme_guard,
                ansi_background: editor.ansi_background.as_ref(),
                cfg,
            },
            buffer_metadata: metadata_ref,
            grouped_subtrees: grouped_ref,
            pane_chrome,
            described_panes,
            lsp_waiting: state.lsp_waiting,
            hide_cursor: state.hide_cursor,
            hardware_cursor,
            screen_width,
            placeholder_hint: &placeholder_hint,
        };
        let mut stores = Stores {
            buffers: buffers_mut,
            event_logs: event_logs_mut,
            composite_buffers: composite_buffers_mut,
            composite_view_states: composite_view_states_mut,
            split_view_states: Some(vs_map),
            cell_theme_map: cell_theme_map_mut,
        };
        f(&facts, &mut stores, &*mgr)
    })
}

/// The frame's host painter: one callback, resolving a `Draw::Host` to the
/// leaf it names — a pane's content, an embedded window — and painting it
/// (design §3.7.8). Every region of the frame is native; the cells the
/// painter still writes are inside these leaves.
impl crate::view::shell::fold::HostPainter for BodyPainter<'_> {
    fn paint_host(&mut self, target: HostTarget, rect: Rect, buf: &mut Buffer) {
        match target {
            HostTarget::Pane(leaf) => self.pane(leaf, rect, buf),
            HostTarget::Embed(window_id) => paint_embed(
                self.editor,
                fresh_core::WindowId(window_id as u64),
                rect,
                buf,
            ),
            // The overlay prompt card's preview: a buffer the text pipeline
            // renders into the band layout gave it, or another window's
            // grid as an embed paints it — the card's one host band.
            HostTarget::Card(crate::view::shell::overlay_prompt::CardRegion::Preview) => {
                self.editor.paint_card_preview(buf, rect)
            }
            HostTarget::Card(_) => {}
        }
    }
}

/// **The windows whose grids are being painted as embeds, right now.**
///
/// An embed may name the window it is mounted in — that is what the
/// Orchestrator's preview of the current session is — so "is this the active
/// window" cannot be the guard. What cannot happen is a window painting itself
/// inside itself: the embedded grid is folded through the same host painter,
/// which would meet the same embed again and again. This is that stack, and an
/// id already on it paints nothing.
///
/// Thread-local because a paint runs to completion on one thread and the stack
/// is the frame's, not the editor's; the guard pops on drop, so a panic in a
/// painter cannot leave an id behind.
struct EmbedPaint(fresh_core::WindowId);

thread_local! {
    static PAINTING_EMBEDS: std::cell::RefCell<Vec<fresh_core::WindowId>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

impl EmbedPaint {
    fn enter(window: fresh_core::WindowId) -> Option<Self> {
        PAINTING_EMBEDS.with(|s| {
            let mut s = s.borrow_mut();
            match s.contains(&window) {
                true => None,
                false => {
                    s.push(window);
                    Some(EmbedPaint(window))
                }
            }
        })
    }
}

impl Drop for EmbedPaint {
    fn drop(&mut self) {
        PAINTING_EMBEDS.with(|s| {
            let mut s = s.borrow_mut();
            if let Some(at) = s.iter().rposition(|w| *w == self.0) {
                s.remove(at);
            }
        });
    }
}

/// An editor window embedded in a plugin panel, painted into the rectangle
/// layout gave the embed's leaf — as that window's own grid, described the
/// way the frame describes the active window's and laid out in a tree of its
/// own at the embed's size (design §3.7.8).
///
/// **The same nodes, in a tree the frame does not hold.** The embedded
/// window's panes are leaves on that window's own handles (`Window::panes`),
/// its strips and dividers the same `shell::splits` nodes the active grid is
/// made of, its content pass the same reconcile-and-settle the frame runs
/// (`reconcile_body`, `content_body`, over that window), and its paint the
/// same fold through the same `BodyPainter`. The embed's tree is laid out at
/// the embed's box and folded into a buffer of that size, then copied into
/// the frame; the panes of an embedded window are settled in the embed's own
/// coordinates, which is the frame they were laid out in.
///
/// Nothing of the embedded window's is interactive through this tree: the
/// embed's leaf is the pointer's and the keyboard's stop, and the tree is
/// dropped with the paint. Its bars are not offered (`Editor::embed_grid`):
/// a bar in a small box is noise, and the frame's own chrome is the one that
/// answers.
///
/// A window id that names no window — `0`, the spec's own "renders empty
/// placeholder rows", or one closed under the panel — paints nothing.
///
/// **The active window is not that case.** A panel may embed the window it is
/// mounted in, and that is the shape issue #2035 is about: the Orchestrator's
/// preview aimed at the current session, whose buffer *group* has to resolve
/// through the window's own panes rather than through the buffer sitting under
/// them. What it must not do is paint itself inside itself, so the guard is a
/// cycle guard ([`EmbedPaint`]) rather than an identity test.
pub(crate) fn paint_embed(
    editor: &mut Editor,
    window: fresh_core::WindowId,
    rect: Rect,
    buf: &mut Buffer,
) {
    if rect.width == 0 || rect.height == 0 {
        return;
    }
    if !editor.windows.contains_key(&window) {
        return;
    }
    let Some(_painting) = EmbedPaint::enter(window) else {
        return;
    };
    // A previewed window whose workspace has not been restored yet is
    // restored on its first paint, so the embed shows real content.
    editor.materialize_window(window);
    let Some(splits) = editor.embed_grid(window) else {
        return;
    };
    let pane_chrome = splits.chrome.clone();
    let panes = crate::view::shell::geometry::panes_of(&splits);
    let local = Rect::new(0, 0, rect.width, rect.height);

    // The embedded grid's own tree: laid out at the embed's size, read for
    // its panes' boxes, painted after the content pass — the frame's two
    // halves, for this grid.
    let mut ui: fresh_ui::Ui<crate::view::shell::msg::UiMsg> = fresh_ui::Ui::new();
    ui.lay_out(
        crate::view::shell::splits::overlay(&splits),
        fresh_ui::Size::new(rect.width, rect.height),
    );
    let rects = PaneRects::read(&ui, panes, local);
    let state = BodyState {
        lsp_waiting: false,
        // The active window owns the frame's caret; an embed shows none.
        hide_cursor: true,
    };
    // **The embed's panes record no cell provenance, because they are not
    // painted where they are laid out.** `screen_width: 0` is how the text
    // pipeline is told to skip the theme map (`render_line::cells`): this grid
    // is folded into a buffer of its own at `local`, then copied into the
    // frame at the embed's box, so a cell recorded here would be filed at the
    // embed's *local* coordinates — the top-left of the screen — over cells
    // that belong to whatever is really there. The theme inspector reports
    // nothing inside an embed, which is the honest answer until the copy
    // carries provenance with it.
    let mut prepared = reconcile_body(editor, window, state, &rects, 0, &pane_chrome);
    if let Some(p) = prepared.as_mut() {
        content_body(editor, window, state, 0, &pane_chrome, p);
    }
    // The window's PTYs are sized to the panes the embed gives them before
    // the panes paint their grids — a PTY left at the size it had when last
    // active draws a taller frame than the box shows. Not the active
    // window's, though: the frame sizes those to its own panes, and the two
    // sizes would take turns every frame.
    let sized_by_frame = window == editor.active_window;
    if let Some(win) = editor.windows.get_mut(&window).filter(|_| !sized_by_frame) {
        for (leaf, buffer_id) in win.buffer_panes() {
            let Some(content) = rects.content(leaf) else {
                continue;
            };
            if win.terminal_buffers.contains_key(&buffer_id)
                && content.width > 0
                && content.height > 0
            {
                win.resize_terminal(buffer_id, content.width, content.height);
            }
        }
    }
    let spec = ui.paint();
    let palette = editor.shell_palette();
    let mut scratch = Buffer::empty(local);
    let mut body =
        BodyPainter::new(editor, window, state, pane_chrome, rects, prepared).for_embed();
    crate::view::shell::fold::fold(spec, &mut scratch, &palette, &mut body);
    drop(body);

    // Into the frame, at the embed's box, clipped to the frame.
    for y in 0..rect.height {
        for x in 0..rect.width {
            let (tx, ty) = (rect.x.saturating_add(x), rect.y.saturating_add(y));
            if tx < buf.area.right() && ty < buf.area.bottom() {
                buf[(tx, ty)] = scratch[(x, y)].clone();
            }
        }
    }
}

/// The backend's half of theming: a theme name resolved to concrete colours.
///
/// `fresh-ui` never says what anything looks like — an item carries a
/// [`ThemeKey`], a name for *where its appearance comes from*, and mapping that
/// name is the backend's job. This is the same lookup `*Colors::from_theme`
/// performs for the existing controls, expressed once for the shell.
///
/// It is a snapshot of the colours rather than a borrow of the theme, so the
/// fold can hold it while the rest of the editor is mutably borrowed.
pub struct ShellPalette {
    theme: std::sync::Arc<crate::view::theme::Theme>,
}

impl crate::view::shell::fold::Palette for ShellPalette {
    fn style(&self, theme: &fresh_ui::ThemeKey) -> Style {
        shell_theme::resolve(theme.as_str(), &self.theme)
    }
}

/// The shell's theme names, and the one rule for reading them.
///
/// **A name is real theme keys, not a name of our own.** A cell needs a
/// foreground and a background, and an `Item` carries exactly one `ThemeKey` —
/// so a shell name is a *pair*, written `fg_key/bg_key`, optionally followed by
/// a text attribute (`+bold`, `+underline`). Both halves go through
/// [`Theme::resolve_theme_key`], the editor's existing table-generated
/// resolver, so no name is invented here and every colour on screen traces to
/// a theme entry a user can edit.
///
/// This replaced a hand-written match of twenty-odd arms over names like
/// `menu.bar.item.active.mnemonic` — six spellings for two orthogonal
/// attributes, which is the combinatorial blow-up that arrives in earnest with
/// the file explorer (git status × selection × cut × focus). A grammar does not
/// blow up; a list of names does.
///
/// It also converges with the theme inspector, which has always recorded
/// provenance as exactly this pair (`ThemeRun { fg_key, bg_key }`). The display
/// list and the inspector now say the same thing in the same words.
///
/// **[`Ink`] is the value; the written name is how it travels.** The grammar
/// above is a serialisation, because `fresh-ui` carries one opaque
/// `ThemeKey` per item and never interprets it — so the shell builds an `Ink`,
/// writes it into that slot, and reads it back with [`Ink::parse`]. There is
/// one parser and one writer, and neither is reachable from a description:
/// "the same background, a different foreground" is a field assignment, and an
/// attribute is one of five constants rather than a word that might be
/// misspelled. Three call sites used to do that layering by splitting the
/// sentence apart and reassembling it, and they did not agree with each other.
pub mod shell_theme {
    use std::borrow::Cow;
    use std::fmt;

    use ratatui::style::{Color, Modifier, Style};

    use crate::view::theme::{Theme, ThemeStyle};

    /// One half of an [`Ink`]: where a colour comes from.
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub enum Paint {
        /// A theme entry, resolved through the editor's own table.
        Key(Cow<'static, str>),
        /// A colour with no name behind it.
        ///
        /// **The one thing here that is not traceable to a theme entry, and it
        /// is honest about that.** A plugin can hand the editor an
        /// `OverlayColorSpec::Rgb`, and the markdown renderer chooses its own
        /// span colours — arbitrary runtime values no theme ever declared, so
        /// there is no key to name them with. [`Ink::names`] reports `None` for
        /// such a half, which is the true answer for a colour nobody named.
        ///
        /// What replaces it: plugins **register** their colours as named keys
        /// (`plugin.git.status_added_fg`) and `resolve_theme_key` gains a
        /// dynamic tier for them, at which point a plugin colour becomes an
        /// ordinary, inspectable, user-overridable name and this variant can
        /// go. See §6.2 of the migration doc.
        Lit(Color),
        /// A name a **plugin** asked for, over the half that stands if the
        /// theme has no such entry.
        ///
        /// **A plugin's theme key is data, not one of our names.** Everything
        /// else here is written by the shell, so a name that does not resolve
        /// is a typo and the `debug_assert` in [`resolve`] is right to say so.
        /// A key that arrived in an `OverlayColorSpec` is the plugin author's,
        /// and the editor's table is under no obligation to know it —
        /// `git_history.ts` colours commit hashes `syntax.number`, which no
        /// theme has ever had.
        ///
        /// The painter's answer was per half and implicit: it set `fg` only
        /// when the key resolved, so an unknown one left the row's own
        /// foreground in place. `Ink::style` is all-or-nothing, so the same
        /// name dropped the *whole run* to the editor's plain ground — and
        /// tripped the assert. This variant is that implicit fallback written
        /// down: the plugin's name, and what it falls back to, both stated.
        Asked {
            name: Cow<'static, str>,
            under: Box<Paint>,
        },
        /// `over`, faded toward `toward`, keeping `keep` percent of it.
        ///
        /// What a truncated row's tail is drawn in: a name that runs out of
        /// room fades into the row's own ground instead of ending in `…`, so
        /// it reads as "continues" and spends no column on a marker. `toward`
        /// is the run's own background, so the fade lands on whatever the
        /// row is painted over — the selection band included.
        ///
        /// The blend is the pane edge fade's (`view::animation::
        /// fade_color_toward`). A pair it cannot mix (a 256-palette index)
        /// paints `over` as is, so the text stays legible rather than guessing.
        /// The mixed colour is a 24-bit literal and goes through the same
        /// down-conversion as every other on a 256- or 16-colour terminal.
        Mix {
            over: Box<Paint>,
            toward: Box<Paint>,
            keep: u8,
        },
    }

    impl Paint {
        /// A theme key. A `&'static str` — which nearly every call site has —
        /// borrows rather than allocating.
        pub fn key(k: impl Into<Cow<'static, str>>) -> Paint {
            Paint::Key(k.into())
        }

        /// A name a plugin asked for, over what stands without it.
        pub fn asked(name: impl Into<Cow<'static, str>>, under: Paint) -> Paint {
            Paint::Asked {
                name: name.into(),
                under: Box::new(under),
            }
        }

        /// `over` faded toward `toward`; see [`Paint::Mix`].
        pub fn mix(over: Paint, toward: Paint, keep: u8) -> Paint {
            Paint::Mix {
                over: Box::new(over),
                toward: Box::new(toward),
                keep: keep.min(100),
            }
        }

        /// The key behind this half, when there is one.
        ///
        /// A plugin's asked-for name counts: it is what this half is *for*,
        /// and the theme inspector's job is to report provenance rather than
        /// to grade it.
        pub fn name(&self) -> Option<&str> {
            match self {
                Paint::Key(k) => Some(k),
                Paint::Asked { name, .. } => Some(name),
                Paint::Lit(_) => None,
                Paint::Mix { over, .. } => over.name(),
            }
        }

        /// The key **the shell itself wrote**, which is the only kind that can
        /// be a typo — see [`resolve`]'s assertion.
        fn declared(&self) -> Option<&str> {
            match self {
                Paint::Key(k) => Some(k),
                Paint::Asked { .. } | Paint::Lit(_) => None,
                Paint::Mix { over, toward, .. } => over.declared().or(toward.declared()),
            }
        }

        /// The colour this half resolves to under `theme`.
        pub(crate) fn color(&self, theme: &Theme) -> Option<Color> {
            match self {
                Paint::Key(k) => theme.resolve_theme_key(k),
                Paint::Lit(c) => Some(*c),
                // The same two-step the painter used for an
                // `OverlayColorSpec::ThemeKey` — one of the sixteen names, or
                // a theme entry — and then what stands without either.
                Paint::Asked { name, under } => crate::view::theme::named_color_from_str(name)
                    .or_else(|| theme.resolve_theme_key(name))
                    .or_else(|| under.color(theme)),
                // The pane edge fade's own blend (`shade_row_toward_background`),
                // so a faded name and a faded scroll edge are the same fade.
                Paint::Mix { over, toward, keep } => {
                    let fg = over.color(theme)?;
                    toward
                        .color(theme)
                        .and_then(|bg| {
                            crate::view::animation::fade_color_toward(
                                fg,
                                bg,
                                f32::from(*keep) / 100.0,
                            )
                        })
                        .or(Some(fg))
                }
            }
        }

        /// Read one half of the written form back.
        ///
        /// `#7ee787` is a 24-bit literal, `#i42` a palette index, `#Yellow`
        /// one of the sixteen names; anything else is a theme key.
        fn parse(half: &str) -> Option<Paint> {
            // `~keep:over^toward`: checked first, because either side may
            // itself be an `asked|under` pair. Neither a key, a literal nor an
            // asked pair contains a `^`, so the first one separates them.
            if let Some(rest) = half.strip_prefix('~') {
                let (keep, pair) = rest.split_once(':')?;
                let (over, toward) = pair.split_once('^')?;
                return Some(Paint::mix(
                    Paint::parse(over)?,
                    Paint::parse(toward)?,
                    keep.parse().ok()?,
                ));
            }
            // `asked|under`: neither a key nor a literal contains a pipe, so
            // the first one separates the plugin's name from its fallback.
            if let Some((name, under)) = half.split_once('|') {
                if name.is_empty() {
                    return None;
                }
                return Some(Paint::asked(name.to_string(), Paint::parse(under)?));
            }
            let Some(rest) = half.strip_prefix('#') else {
                return (!half.is_empty()).then(|| Paint::Key(Cow::Owned(half.to_string())));
            };
            let c = match rest.as_bytes() {
                _ if rest.len() == 6 && rest.bytes().all(|b| b.is_ascii_hexdigit()) => {
                    let byte = |i: usize| u8::from_str_radix(&rest[i..i + 2], 16).ok();
                    Color::Rgb(byte(0)?, byte(2)?, byte(4)?)
                }
                [b'i', ..] => Color::Indexed(rest[1..].parse().ok()?),
                _ => crate::view::theme::named_color_from_str(rest)?,
            };
            Some(Paint::Lit(c))
        }
    }

    impl fmt::Display for Paint {
        /// **Every colour round-trips.** An earlier spelling wrote only
        /// `Color::Rgb` as a triple and answered `editor.fg` for everything
        /// else — and theme colours are frequently one of the sixteen names
        /// (`file_status_modified_fg` is `Yellow` in the built-in dark theme),
        /// so every plugin-decorated row in the file explorer silently painted
        /// in the panel's ordinary ink. Nothing failed; it just looked
        /// undecorated.
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Paint::Key(k) => f.write_str(k),
                Paint::Asked { name, under } => write!(f, "{name}|{under}"),
                Paint::Mix { over, toward, keep } => write!(f, "~{keep}:{over}^{toward}"),
                Paint::Lit(Color::Rgb(r, g, b)) => write!(f, "#{r:02x}{g:02x}{b:02x}"),
                Paint::Lit(Color::Indexed(i)) => write!(f, "#i{i}"),
                Paint::Lit(other) => write!(
                    f,
                    "#{}",
                    crate::view::theme::token_color_named_from_ratatui(*other)
                ),
            }
        }
    }

    /// The text attributes the grammar can spell.
    ///
    /// Reserved for attributes that are *structural* rather than themed: a
    /// mnemonic is underlined because it is a mnemonic. They compose with any
    /// pair and with each other, which is why they are grammar rather than
    /// more names.
    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub struct Attrs(u8);

    impl Attrs {
        pub const NONE: Attrs = Attrs(0);
        pub const BOLD: Attrs = Attrs(1 << 0);
        pub const UNDERLINE: Attrs = Attrs(1 << 1);
        pub const ITALIC: Attrs = Attrs(1 << 2);
        pub const STRIKETHROUGH: Attrs = Attrs(1 << 3);
        /// How the editor spells "present but receding" — a disabled command,
        /// a suggestion's source label. The painters that owned those surfaces
        /// reached for `Modifier::DIM` directly, which no theme can override
        /// and no name could carry until this grammar existed.
        pub const DIM: Attrs = Attrs(1 << 4);
        /// **A block caret is an attribute, not a colour.** A form control on
        /// a modal overlay has no hardware cursor to place, so the runtime
        /// draws its caret as one reverse-video cell — an `OverlayOptions`
        /// with `reversed: true`. The grammar had no word for it, so every
        /// such caret was dropped on the way into a run: the Settings text
        /// fields, a `TextList`'s add slot and the JSON editor all showed a
        /// bracketed box with nothing in it while the user was typing.
        pub const REVERSED: Attrs = Attrs(1 << 5);

        /// The written spelling of each, and the only place the two forms are
        /// paired: [`Attrs::named`] and [`fmt::Display`] both read this.
        const SPELLINGS: [(Attrs, &'static str, Modifier); 6] = [
            (Attrs::BOLD, "bold", Modifier::BOLD),
            (Attrs::UNDERLINE, "underline", Modifier::UNDERLINED),
            (Attrs::ITALIC, "italic", Modifier::ITALIC),
            (Attrs::STRIKETHROUGH, "strikethrough", Modifier::CROSSED_OUT),
            (Attrs::DIM, "dim", Modifier::DIM),
            (Attrs::REVERSED, "reversed", Modifier::REVERSED),
        ];

        /// One attribute by its written name.
        pub fn named(word: &str) -> Option<Attrs> {
            Self::SPELLINGS
                .iter()
                .find(|(_, n, _)| *n == word)
                .map(|(a, _, _)| *a)
        }

        /// Several at once, by name. Words the grammar does not know are
        /// dropped — see [`Ink::parse`] on why reading stays forgiving while
        /// writing cannot go wrong.
        pub fn all_named<'a>(words: impl IntoIterator<Item = &'a str>) -> Attrs {
            words
                .into_iter()
                .filter_map(Attrs::named)
                .fold(Attrs::NONE, |a, b| a | b)
        }

        pub fn contains(self, other: Attrs) -> bool {
            self.0 & other.0 == other.0
        }

        /// What ratatui paints for these.
        pub fn modifier(self) -> Modifier {
            Self::SPELLINGS
                .iter()
                .filter(|(a, _, _)| self.contains(*a))
                .fold(Modifier::empty(), |m, (_, _, r)| m | *r)
        }

        /// The attributes a ratatui `Style` already carries, for content that
        /// arrives styled rather than named — a markdown span, a plugin's run.
        /// Modifiers the grammar cannot spell are dropped, which is the same
        /// answer as writing a name it cannot read back.
        pub fn from_modifier(m: Modifier) -> Attrs {
            Self::SPELLINGS
                .iter()
                .filter(|(_, _, r)| m.contains(*r))
                .fold(Attrs::NONE, |acc, (a, _, _)| acc | *a)
        }
    }

    impl std::ops::BitOr for Attrs {
        type Output = Attrs;
        fn bitor(self, rhs: Attrs) -> Attrs {
            Attrs(self.0 | rhs.0)
        }
    }

    impl fmt::Display for Attrs {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            for (a, name, _) in Attrs::SPELLINGS {
                if self.contains(a) {
                    write!(f, "+{name}")?;
                }
            }
            Ok(())
        }
    }

    /// A cell's appearance, as the shell states it: two paints and the
    /// attributes on top.
    ///
    /// **This is the value; the string is how it travels.** `fresh-ui` carries
    /// one opaque [`fresh_ui::ThemeKey`] per item and never interprets it, so
    /// an `Ink` is written into that slot by [`fmt::Display`] and read back by
    /// [`Ink::parse`]. Building one cannot produce a name the grammar cannot
    /// read: a half is a key or a colour, an attribute is one of five, and
    /// "the same background, a different foreground" is a field assignment
    /// rather than surgery on a sentence.
    ///
    /// That surgery is what this replaced. Three call sites split a name on
    /// `/`, split the tail on `+`, and reassembled it — and they did not agree:
    /// swapping a background kept the attributes while setting attributes
    /// dropped them, in the same function.
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub struct Ink {
        pub fg: Paint,
        pub bg: Paint,
        pub attrs: Attrs,
    }

    impl Ink {
        pub fn new(fg: Paint, bg: Paint) -> Ink {
            Ink {
                fg,
                bg,
                attrs: Attrs::NONE,
            }
        }

        /// The common case: both halves are theme keys.
        pub fn keys(fg: impl Into<Cow<'static, str>>, bg: impl Into<Cow<'static, str>>) -> Ink {
            Ink::new(Paint::key(fg), Paint::key(bg))
        }

        /// The same background, a different foreground.
        ///
        /// A ratatui `Style` with only `fg` set leaves the cell's background
        /// alone. That is how the explorer's caret sits *on* the selection
        /// highlight rather than punching a hole in it. An `Item` carries one
        /// theme name and the fold always writes both halves, so "keep the
        /// background" cannot be left unsaid: it is this.
        pub fn with_fg(mut self, fg: Paint) -> Ink {
            self.fg = fg;
            self
        }

        /// The companion: the same foreground, a different background.
        pub fn with_bg(mut self, bg: Paint) -> Ink {
            self.bg = bg;
            self
        }

        /// Add attributes to whatever this already carries.
        pub fn plus(mut self, attrs: Attrs) -> Ink {
            self.attrs = self.attrs | attrs;
            self
        }

        /// Replace the attributes outright.
        pub fn with_attrs(mut self, attrs: Attrs) -> Ink {
            self.attrs = attrs;
            self
        }

        /// The two halves as *names*. A half that is a literal has no name by
        /// construction — that is what a literal is — and reports `None`.
        ///
        /// This is the theme inspector's provenance, read out of the value
        /// rather than carried beside it.
        pub fn names(&self) -> (Option<&str>, Option<&str>) {
            (self.fg.name(), self.bg.name())
        }

        /// What ratatui paints for this.
        ///
        /// The attributes the theme declares for either key compose with the
        /// structural ones the ink asked for — every key may carry them, so a
        /// background key's (an underlined `diagnostic.error_bg`, say) counts
        /// as much as a foreground key's.
        pub fn style(&self, theme: &Theme) -> Option<Style> {
            let (fg, bg) = (self.fg.color(theme)?, self.bg.color(theme)?);
            let declared = [self.fg.name(), self.bg.name()]
                .into_iter()
                .flatten()
                .fold(Modifier::empty(), |m, k| m | theme.resolve_modifier_key(k));
            Some(
                Style::default()
                    .fg(fg)
                    .bg(bg)
                    .add_modifier(self.attrs.modifier() | declared),
            )
        }

        /// Read the written form back.
        ///
        /// **Forgiving where writing is not.** A word after `+` that the
        /// grammar does not know is dropped rather than failing the whole name,
        /// because the alternative — falling back to the editor's plain ground
        /// — turns a typo in one attribute into a surface painted in the wrong
        /// colours entirely. Nothing can *write* such a word: [`Attrs`] has
        /// five constants and no other constructor.
        pub fn parse(name: &str) -> Option<Ink> {
            let mut words = name.split('+');
            let pair = words.next()?;
            let (fg, bg) = pair.split_once('/')?;
            Some(Ink {
                fg: Paint::parse(fg)?,
                bg: Paint::parse(bg)?,
                attrs: Attrs::all_named(words),
            })
        }
    }

    impl fmt::Display for Ink {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{}/{}{}", self.fg, self.bg, self.attrs)
        }
    }

    /// Build a name from two theme keys.
    ///
    /// The string form of [`Ink::keys`], for a caller that has a borrowed key
    /// rather than a `'static` one.
    pub fn pair(fg: &str, bg: &str) -> String {
        format!("{fg}/{bg}")
    }

    /// The same, with text attributes the theme does not carry.
    pub fn attrs(fg: &str, bg: &str, attrs: &[&str]) -> String {
        Ink {
            fg: Paint::Key(Cow::Owned(fg.to_string())),
            bg: Paint::Key(Cow::Owned(bg.to_string())),
            attrs: Attrs::all_named(attrs.iter().copied()),
        }
        .to_string()
    }

    /// Resolve a shell name to a concrete style.
    ///
    /// An unreadable or unknown name falls back to the editor's own ground
    /// rather than failing, so a surface that has not been themed yet renders
    /// plainly instead of not at all.
    ///
    /// **But not quietly.** The fallback is what a *release* build should do
    /// with a name it cannot read; a name that does not resolve is always a
    /// bug, and a silent one — the surface simply comes out in the editor's
    /// plain colours, which on most themes is close enough to the popup ground
    /// to look like nothing at all. Ten of them had accumulated across the
    /// migrated tree (`ui.selection_bg` and `ui.line_number_fg` among them,
    /// whose fields live under `editor`, and four `ui.diagnostic_*` whose
    /// section is `diagnostic`); the settings tree's unfocused cursor was one,
    /// and it had simply stopped being drawn. Every test run now says so.
    pub fn resolve(name: &str, theme: &Theme) -> Style {
        let Some(ink) = Ink::parse(name) else {
            // Not a name at all — an empty theme, or a literal the grammar
            // cannot read. The forgiving path, as documented.
            return base(theme);
        };
        debug_assert!(
            [ink.fg.declared(), ink.bg.declared()]
                .into_iter()
                .flatten()
                .all(|k| theme.resolve_theme_key(k).is_some()),
            "shell theme name {name:?} names a key that is not one: \
             `Theme::resolve_theme_key` does not know it, so the whole \
             surface falls back to the editor's plain ground"
        );
        ink.style(theme).unwrap_or_else(|| base(theme))
    }

    /// The two halves of a written name, where each is a *name* rather than a
    /// literal. [`Ink::names`] on a parsed name.
    pub fn names(theme: &str) -> (Option<String>, Option<String>) {
        let Some(ink) = Ink::parse(theme) else {
            return (None, None);
        };
        let (fg, bg) = ink.names();
        (fg.map(str::to_string), bg.map(str::to_string))
    }

    /// A concrete colour as a name, for the literal case above.
    pub fn literal(c: Color) -> String {
        Paint::Lit(c).to_string()
    }

    fn base(theme: &Theme) -> Style {
        Style::default()
            .theme_fg(theme, "editor.fg")
            .theme_bg(theme, "editor.bg")
    }
}

impl Editor {
    /// Snapshot the colours the shell's themes resolve to this frame.
    pub(crate) fn shell_palette(&self) -> ShellPalette {
        ShellPalette {
            theme: self.theme.read().unwrap().clone().into(),
        }
    }
}

/// What a press on a settings *card* means.
///
/// **The translation table already existed; it was written in geometry.**
/// Every `hit_rect(&out, "<kind>", "<event>", …)` call in `render_control`
/// paired a widget hit with the `ControlLayoutInfo` field it filled, and every
/// arm of `SettingsLayout::hit_test` turned that field back into a
/// `SettingsHit` by comparing a cell against it. The rectangle in the middle
/// is what goes: the runtime already names the kind and the event, the row
/// index rides in the payload, and the control's key names the item. So this
/// is the same table with the geometry taken out of it.
///
/// The answer goes to `dispatch_settings_hit`, which is the body the web's
/// `/settings` route calls by name — so a click still does the same thing in
/// both frontends.
impl Editor {
    pub(crate) fn settings_widget_hit(
        &mut self,
        hit: &crate::widgets::WidgetEvent,
        byte: Option<usize>,
        clicks: u8,
    ) {
        use crate::view::settings::items::SettingControl;
        use crate::view::settings::SettingsHit;

        // A list row's own key is the row's; the list it belongs to is the
        // owner, and that is the one keyed by the control's path.
        let key = hit.owner_key.as_deref().unwrap_or(hit.widget_key.as_str());
        // `{path}` for a scalar, `{path}::list` / `{path}::add` for the two
        // lists a composite control owns.
        let (path, part) = match key.split_once("::") {
            Some((p, s)) => (p, s),
            None => (key, ""),
        };
        let Some(state) = self.settings_state.as_ref() else {
            return;
        };
        let Some(page) = state.pages.get(state.selected_category) else {
            return;
        };
        let Some(idx) = page.items.iter().position(|i| i.path == path) else {
            return;
        };
        let row = || {
            hit.payload
                .get("index")
                .and_then(|v| v.as_u64())
                .unwrap_or(0) as usize
        };
        let resolved = match (hit.widget_kind, hit.event_type) {
            ("toggle", _) => SettingsHit::ControlToggle(idx),
            ("number", "number_value") => SettingsHit::ControlNumberValue(idx),
            ("dropdown", "dropdown_select") => SettingsHit::ControlDropdownOption(idx, row()),
            ("dropdown", _) => SettingsHit::ControlDropdown(idx),
            // A text list's fields are keyed by row: an item's, or the add
            // row's — `usize::MAX` there, a row past every item.
            ("text", _) => match crate::view::settings::live::text_list::row_of(key) {
                Some(Some(i)) => SettingsHit::ControlTextListRow(idx, i),
                Some(None) => SettingsHit::ControlTextListRow(idx, usize::MAX),
                None => SettingsHit::ControlText(idx),
            },
            // An item's `[x]`.
            ("button", _) => match part.strip_prefix("remove::").and_then(|i| i.parse().ok()) {
                Some(i) => SettingsHit::ControlTextListRemove(idx, i),
                None => SettingsHit::Item(idx),
            },
            // A row of a map's or an object array's list: an entry, or the
            // add row last, which a map names apart.
            ("list", _) => {
                let r = row();
                match (&page.items[idx].control, page.items[idx].control.add_row()) {
                    (SettingControl::Map { .. }, Some(add)) if add == r => {
                        SettingsHit::ControlMapAddNew(idx)
                    }
                    _ => SettingsHit::ControlMapRow(idx, r),
                }
            }
            ("dual_list", _) => match hit.payload.get("column").and_then(|v| v.as_str()) {
                Some("included") => SettingsHit::ControlDualListIncluded(idx, row()),
                _ => SettingsHit::ControlDualListAvailable(idx, row()),
            },
            // Anything else on a card is a press on the card: select it.
            _ => SettingsHit::Item(idx),
        };
        // A press on a text field also says *where* in the value the caret
        // goes (#2573). The press reports its byte in the field's own row;
        // the event's payload carries the breadcrumbs that undo the field's
        // layout, measured from that same row start.
        //
        // **This used to render the control a second time and measure the row
        // it produced**, because a column cannot be turned into a byte without
        // laying the text out — and the width it had to be laid out at was a
        // rectangle read back off the tree, with a comment explaining that a
        // byte resolved at any other width is not the byte under the pointer.
        // A byte needs none of that: the shaping that drew the row is the one
        // that answered.
        let caret = match resolved {
            SettingsHit::ControlText(_) | SettingsHit::ControlTextListRow(..) => {
                byte.and_then(|b| crate::widgets::value_byte_from_hit(hit, b))
            }
            _ => None,
        };

        // A map row activates on a *double* click and its add row on a
        // single one (#604), so the press's own doubleness travels with it —
        // the same bit `handle_settings_mouse` was handed. It rides on the
        // fact rather than being fetched back off the editor: the node that
        // saw the press is the one that knows, and `List`'s activation
        // handler is given its `Event` for exactly this.
        let dbl = clicks >= 2;
        self.dispatch_settings_hit(resolved, dbl);
        if let Some(byte) = caret {
            if let Some(s) = self.settings_state.as_mut() {
                s.position_text_cursor(byte);
            }
        }
    }
}

/// What a press on the settings dialog's category tree means.
///
/// **Three bodies, two callers.** The TUI reaches them through the tree's own
/// nodes (`UiFact::SettingsCategory` and its two siblings); the web's native
/// settings projection reaches them by name, through `webui::apply_settings`.
/// They were arms of `handle_settings_mouse` keyed on a `SettingsHit` the
/// painter's rectangles produced, so deleting those rectangles would have
/// taken the web's path with them.
impl Editor {
    /// A click on a category row, anywhere on it. A category not yet under
    /// the cursor is selected and expanded; a click on the one already under
    /// it toggles it open or shut when it can be, and otherwise takes its
    /// page back to the top as any other selection does.
    pub(crate) fn settings_select_category(&mut self, idx: usize) {
        use crate::view::settings::state::FocusTarget;
        if let Some(s) = self.settings_state.as_mut() {
            s.focus_on(FocusTarget::Categories);
            if s.selected_category == idx
                && s.tree_cursor_section.is_none()
                && s.is_category_expandable(idx)
            {
                s.toggle_category_expanded(idx);
                return;
            }
        }
        self.settings_pick_category(idx);
    }

    /// Select a category and take its page to the top, expanding it in the
    /// tree — a click on an unselected row, or any click in the narrow strip.
    pub(crate) fn settings_pick_category(&mut self, idx: usize) {
        use crate::view::settings::state::FocusTarget;
        if let Some(s) = self.settings_state.as_mut() {
            s.focus_on(FocusTarget::Categories);
            s.selected_category = idx;
            s.selected_item = 0;
            s.body_anchor.scroll_to(fresh_ui::Point::ZERO);
            // A click lands the cursor on the category row itself, even after
            // auto-expand reveals its sections — which is where keyboard
            // Up/Down arrives too.
            s.tree_cursor_section = None;
            s.auto_expand_current_category();
        }
    }

    pub(crate) fn settings_jump_to_section(&mut self, cat: usize, section: usize) {
        use crate::view::settings::state::FocusTarget;
        if let Some(s) = self.settings_state.as_mut() {
            s.jump_to_section(cat, section);
            // `jump_to_section` also serves search and the keyboard, where
            // moving focus to the body is right; a click in the tree keeps
            // the tree focused.
            s.focus_on(FocusTarget::Categories);
        }
    }
}

impl Editor {
    /// Offer an input to the shell's tree before the legacy path sees it.
    ///
    /// The first of the three stages S1 describes: the legacy modal-capture
    /// band still runs ahead of everything, the shell is offered the event
    /// next, and the existing walk remains the floor. Returns whether the tree
    /// claimed it.
    ///
    /// Only migrated surfaces carry handlers — every region is still a `Host`
    /// leaf standing in for a painter that has not moved — so anything the
    /// tree declines reaches the legacy path exactly as before. A surface
    /// starts taking its own input the moment it stops being a `Host`.
    pub(crate) fn shell_dispatch(&mut self, input: fresh_ui::Input) -> Dispatched {
        // **The previous frame's settle is applied before this input is
        // routed, never after it.**
        //
        // A settle's facts are produced by `ui.frame` and left in
        // `Ui::pending_messages`; the only drain is here. Taken *after*
        // `dispatch`, they are applied after everything this key decided —
        // so a focus the key just moved is overwritten by where focus was
        // one frame ago. The dock's `/` was exactly that: the applier moved
        // the panel's focus to the filter, and the mount frame's pending
        // `WidgetFocus { sessions }` landed on top of it in the same
        // `apply_shell_messages` loop, so every character typed after it was
        // routed to the session list and the filter never filtered.
        //
        // Applied first, they say what was true when the key arrived, which
        // is what the routers below read (`router::WidgetPanelView`'s
        // `focus_key` is the registry's, and the registry is the tree's
        // mirror). What `dispatch` itself queues is still drained below and
        // applied with the messages it routed.
        self.apply_settled_shell_messages();
        // **And the tree is brought up to the facts before the input is
        // routed over it.** A panel write since the last frame — a focus the
        // host decided, a spec a plugin pushed — is carried to the tree by a
        // frame, and a key that arrives before that frame would otherwise be
        // resolved from where focus *was*. See
        // `Editor::shell_description_stale`.
        self.lay_out_shell_if_stale();
        self.apply_settled_shell_messages();
        let Some(mut ui) = self.shell_ui.take() else {
            return Dispatched::default();
        };
        // Snapshotted before a single message is applied. See [`EventFacts`].
        let facts = EventFacts {
            menu_open_before: self.menu_state.active_menu,
            at: input
                .position()
                .map(|p| (p.x.max(0) as u16, p.y.max(0) as u16))
                .unwrap_or_default(),
        };
        let result = ui.dispatch(input);
        // **What this dispatch itself queued, drained before `needs_frame` is
        // asked.**
        //
        // `dispatch` returns what handlers produced while routing. What
        // `apply_autofocus` decides when it *settles* focus — a scope opening,
        // a focused element going away — goes into `Ui::pending_messages`
        // instead, and until this pair of drains nothing in the editor ever
        // took it. Two costs, both live:
        //
        // 1. A focus change the tree decided never reached the host, so the
        //    plugin's `focus` event did not fire for it and the registry's
        //    focus key silently diverged from the tree's.
        // 2. `needs_frame()` is `true` while that queue is non-empty
        //    (`fresh-ui/src/schedule.rs`), and `tree_stale` below reads it. So
        //    one settle left the editor reporting "changed" for every input
        //    event thereafter — repainting unconditionally, forever, which is
        //    exactly what the comment below sets out to avoid. Anything
        //    waiting for the frame to go quiet waited for good;
        //    `dock_pointer_at_rest_requests_no_frame` is that test.
        //
        // Applied with the routed messages below rather than dropped, because
        // these are facts the host is supposed to act on. What a *frame* left
        // pending was taken above, before routing; what is here is this
        // dispatch's own — a handler that asked for focus imperatively.
        let settled = ui.take_messages();
        // **A change is not always a message.** A widget that keeps its own
        // hover — every `List` and `Tree` — writes `hovered` through an
        // updater and produces nothing, precisely so the host is not bothered
        // with it; `dispatch` does not rebuild, so the write is sitting in the
        // scheduler waiting for the next frame that never got asked for. The
        // completion popup was the symptom: its rows never lit under the
        // pointer while the menu bar's did, because the menu bar's hover is a
        // `UiFact` and a `List`'s is not. `needs_frame` is the library's own
        // answer to "is the frame stale" — a dirty element, a queued mutation,
        // a behavior with something to deliver — and it is the right one to
        // ask here.
        let tree_stale = ui.needs_frame();
        let autoscroll = ui.drag_autoscroll();
        let dragging = ui.dragging();
        self.shell_ui = Some(ui);
        self.note_drag_autoscroll(autoscroll);
        // Claimed is reported, not inferred. Producing a message and taking
        // the event are different things: a hover moves a highlight without
        // claiming the pointer, and a dismissal closes a menu while leaving a
        // right-click to go on and open the next one.
        let claimed = result.claimed;
        let wheel_whole = result.wheel_whole;
        // **Claiming and changing are different things**, and both answers are
        // needed. A hover moves a highlight without claiming — the event goes
        // on to the plugin `mouse_move` hook, the terminal-link tracker and
        // the LSP hover probe — and the frame it changed still has to be
        // drawn. That second half went missing with the pointer walk:
        // `update_hover_target` used to return "the target moved, redraw" and
        // nothing replaced it, so every hover the tree owns — the menu bar's
        // labels, the explorer's rows, the status bar's segments, a
        // separator, a tab — restyled a frame nobody asked for.
        //
        // A message is *a* change — a `UiFact` exists to be reacted to — but
        // not the only one: see `tree_stale` above. A motion that crosses no
        // element boundary produces neither, which is what still keeps an idle
        // pointer from drawing a frame.
        let changed = tree_stale || !result.msgs.is_empty();
        let mut msgs = result.msgs;
        msgs.extend(settled);
        let mut applied = self.apply_shell_messages(msgs, facts);
        applied.wheel_whole = wheel_whole;
        // **A drag ends when the tree's does**, after its drop was applied:
        // dropped, released off every row, or its row gone before the
        // release — the tree knows which drag is held, and nothing else
        // needs to be told.
        if dragging {
            // Where a held tree drag is now, told once for the whole event.
            self.flush_widget_drag();
        } else {
            self.end_widget_drag();
            self.explorer_drag = None;
        }
        // The explorer's move preview follows the drag: where it is now, or
        // gone with it if it ended without a drop.
        self.sync_explorer_drag_preview();
        // **The claim is the tree's word, and only the tree's.** A seam that
        // hands a key to a host interior — the prompt's, a focused panel's —
        // `stop()`s it, because the key *is* that surface's: what the surface
        // does with a key it does not bind is its own business, and for
        // both that business is handing it on to the editor's own keyboard
        // (`Editor::hand_key_to_editor`, from the applier). There is no
        // second verdict folded in after the fact; the `Option<bool>` that
        // used to carry one is gone (L2).
        Dispatched {
            claimed,
            changed,
            applied,
        }
    }

    /// A key a surface holding the keyboard does not bind is still the
    /// editor's: the file browser's `Alt+H` and quick-open's `Ctrl+P` reach
    /// their bindings from inside the prompt, and a shortcut a plugin panel
    /// does not bind blurs the dock and falls through. The surface's seam
    /// claimed the key in the tree; this is what the surface does with it.
    pub(crate) fn hand_key_to_editor(&mut self, ev: crossterm::event::KeyEvent) {
        if let Err(e) = self.dispatch_base_key(ev.code, ev.modifiers) {
            tracing::warn!("key handed on from a keyboard seam failed: {e}");
        }
    }

    /// The widget the *tree* holds the keyboard on right now, as the panel's
    /// own key — `None` when focus is outside any described widget, or when
    /// there is no tree yet.
    ///
    /// Read by [`UiFact::WidgetFocus`] to tell a live landing from one a later
    /// settle has already replaced; see the note there.
    pub(super) fn tree_focused_widget_key(&self) -> Option<String> {
        let ui = self.shell_ui.as_ref()?;
        let id = ui.focused()?;
        ui.key_of(id)
            .as_ref()
            .and_then(crate::view::shell::widgets::widget_key_of)
            .map(str::to_string)
    }

    /// Apply what the tree decided on its own since the last input: the
    /// facts `apply_autofocus` leaves in `Ui::pending_messages` when a frame
    /// settles focus.
    ///
    /// **They are the tree's, and they describe the frame that produced them
    /// — so they have to be applied before the next input is routed against
    /// them.** Nothing else drains that queue: `Ui::dispatch` returns only
    /// what handlers produced while routing, and a settle happens during
    /// `Ui::frame`, with no input in hand.
    ///
    /// Default `EventFacts` for the same reason
    /// `Editor::advance_panel_focus_in_tree` uses them: they describe the
    /// pointer event a message was produced *by*, and a settle has none.
    ///
    /// The tree is put back before the facts are applied, because an applier
    /// may reach for it (`advance_panel_focus_in_tree` asks the tree whether
    /// it is holding a panel's focus, and answers "no ring" if it is out).
    pub(super) fn apply_settled_shell_messages(&mut self) {
        let Some(mut ui) = self.shell_ui.take() else {
            return;
        };
        let settled = ui.take_messages();
        self.shell_ui = Some(ui);
        if !settled.is_empty() {
            self.apply_shell_messages(settled, Default::default());
        }
    }

    /// Apply what the tree produced.
    ///
    /// Split out of [`Self::shell_dispatch`] because a dispatch is not the
    /// only thing that produces messages: `Ui::take_messages` carries the ones
    /// framework-initiated activity raises — a focus change asked for
    /// imperatively, which is how a plugin's `FocusAdvance` reaches the tree's
    /// ring (`Editor::advance_panel_focus_in_tree`). One loop, so a fact
    /// cannot mean one thing when a key produced it and another when the host
    /// did.
    pub(super) fn apply_shell_messages(
        &mut self,
        msgs: Vec<crate::view::shell::msg::UiMsg>,
        facts: EventFacts,
    ) -> Applied {
        let mut applied = Applied::default();
        // A message is a change to something the description reads — that
        // is what a `UiFact` is for — so the description is stale once one
        // has been applied, and the next reader lays it out again. Except
        // the pointer's transient facts: a hover, a wheel, a grip's drag
        // change nothing the next input's routing reads, and marking them
        // stale cost a layout per motion report (the geometry pass counts
        // them: `a_divider_drag_that_moves_nothing_lays_out_nothing`).
        //
        // **Marked after the applier, not before it.** A fact describes the
        // tree that produced it, and its applier reads that tree: a
        // `PaneKey`'s applier resolves the key's context off the focus chain
        // the key was routed on. Marked before, that read laid the tree out
        // again — a second full layout for every typed key
        // (`a_typed_key_lays_the_tree_out_once`).
        for msg in msgs {
            let stales = !msg.is_pointer_transient();
            match msg {
                crate::view::shell::msg::UiMsg::Action(action) => {
                    // A key the tree answered never reaches the buffer route
                    // that would clear the prefix.
                    self.active_window_mut().chord_state.clear();
                    // Straight into the pipeline that has always applied
                    // actions; nothing about it changes.
                    if let Err(e) = self.handle_action(action.clone()) {
                        tracing::warn!("shell action {action:?} failed: {e}");
                    }
                }
                crate::view::shell::msg::UiMsg::Ui(fact) => {
                    self.apply_ui_fact(fact, facts, &mut applied)
                }
            }
            if stales {
                self.shell_description_stale = true;
            }
        }
        applied
    }

    /// Apply a fact that did not come from routing an input over the tree:
    /// a press on a control the web laid out itself (`app::native_panels`),
    /// resolved to the fact the tree would have produced for it. Applied as
    /// that fact is, and the description marked stale after it the same way.
    #[cfg(feature = "web")]
    pub(crate) fn apply_native_fact(&mut self, fact: crate::view::shell::msg::UiFact) {
        let mut applied = Applied::default();
        self.apply_ui_fact(fact, EventFacts::default(), &mut applied);
        self.shell_description_stale = true;
    }

    /// Whether a wheel notch over a pane's content was taken by a live
    /// terminal there rather than scrolling the pane.
    ///
    /// The same gate the content's press asks (`pane_content_takes_pointer`),
    /// which is where the ruling lives; a notch simply has nowhere else to go
    /// once the PTY has it.
    fn pane_content_took_wheel(&mut self, x: u16, y: u16) -> bool {
        let Some((ev, _)) = self.shell_pointer_event else {
            return false;
        };
        match self.pane_content_takes_pointer(x, y, ev) {
            Some(Err(e)) => {
                tracing::warn!("terminal wheel forward failed: {e}");
                true
            }
            Some(Ok(_)) => true,
            None => false,
        }
    }

    /// The panel a widget fact's `Slot` names — the same resolution the
    /// `WidgetFocus` applier makes, with the pane-mounted case added: a
    /// pane's panel is the one mounted on the buffer that pane shows.
    pub(crate) fn panel_key_of_slot(
        &self,
        slot: &crate::view::shell::widgets::Slot,
    ) -> Option<crate::widgets::PanelKey> {
        use crate::view::shell::widgets::Slot;
        match slot {
            Slot::Dock => self.panel(crate::app::PanelSlot::Dock),
            Slot::Floating => self.panel(crate::app::PanelSlot::Floating),
            Slot::Sidebar(i) => self.panel(crate::app::PanelSlot::Sidebar(*i)),
            _ => None,
        }
        .map(|p| p.panel_key.clone())
        .or_else(|| match slot {
            Slot::PromptToolbar => self.prompt_toolbar_key(),
            Slot::Pane(leaf) => {
                let buffer = self
                    .window_buffer_panes()
                    .into_iter()
                    .find(|(l, _)| l == leaf)
                    .map(|(_, b)| b)?;
                self.widget_registry
                    .panels_for_buffer(buffer)
                    .into_iter()
                    .next()
            }
            _ => None,
        })
    }

    /// Put a markdown document's caret on `byte`, extending the selection
    /// from its anchor when `extend`, and ask the run's viewport to bring the
    /// row holding that byte into its window. The row is layout's answer —
    /// the tree wrapped the text — which is why the reveal goes through the
    /// anchor rather than through a scroll the host computes.
    pub(crate) fn move_prose_caret(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget: &str,
        byte: usize,
        extend: bool,
    ) {
        let moved = match self
            .widget_registry
            .get_mut(panel_key)
            .and_then(|p| p.instance_states.get_mut(widget))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => {
                match extend {
                    true => editor.set_cursor_from_flat_selecting(byte),
                    false => editor.set_cursor_from_flat(byte),
                }
                true
            }
            _ => false,
        };
        if !moved {
            return;
        }
        self.prose_reveal_for(panel_key)
            .reveal_byte(crate::view::shell::widgets::prose_run_key(widget), byte);
        self.shell_description_stale = true;
    }

    /// The length of a markdown document's text, for a drag past its end.
    fn prose_len(&self, panel_key: &crate::widgets::PanelKey, widget: &str) -> usize {
        match self
            .widget_registry
            .get(panel_key)
            .and_then(|p| p.instance_states.get(widget))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => editor.value().len(),
            _ => 0,
        }
    }

    /// Apply a positional fact — the half of a message that never becomes a
    /// keybinding.
    fn apply_ui_fact(
        &mut self,
        fact: crate::view::shell::msg::UiFact,
        ev: EventFacts,
        applied: &mut Applied,
    ) {
        use crate::view::shell::msg::UiFact;
        // A plugin tree drawn with a move preview's empty row in it reports
        // indexes counting that row; the plugin's rows do not.
        let fact = match fact {
            UiFact::WidgetHit {
                slot,
                event,
                byte,
                clicks,
            } => match self.unsplice_tree_event(&slot, event, false) {
                Some(event) => UiFact::WidgetHit {
                    slot,
                    event,
                    byte,
                    clicks,
                },
                None => return,
            },
            UiFact::WidgetContext { slot, event, x, y } => {
                match self.unsplice_tree_event(&slot, event, false) {
                    Some(event) => UiFact::WidgetContext { slot, event, x, y },
                    None => return,
                }
            }
            UiFact::WidgetDragStart {
                slot,
                event,
                byte,
                clicks,
            } => match self.unsplice_tree_event(&slot, event, false) {
                Some(event) => UiFact::WidgetDragStart {
                    slot,
                    event,
                    byte,
                    clicks,
                },
                None => return,
            },
            UiFact::WidgetDrop { slot, event } => {
                match self.unsplice_tree_event(&slot, event, true) {
                    Some(event) => UiFact::WidgetDrop { slot, event },
                    None => return,
                }
            }
            other => other,
        };
        match fact {
            UiFact::ChordPending { code, modifiers } => {
                self.active_window_mut().chord_state.push((code, modifiers));
            }
            UiFact::ChordAbandoned => {
                self.active_window_mut().chord_state.clear();
            }
            // The tree found the widget; the dispatch behind this is the one
            // all three frontends already share, and it does not change.
            // `None` for the clicked byte: the byte range in the hit is a
            // payload now, not a position the caller resolved.
            UiFact::WidgetHit {
                slot,
                event: hit,
                byte,
                clicks,
            } => {
                // **The byte the press landed on, and nothing is done to it.**
                // A described widget is its own node, so the piece the press
                // sits on begins where the widget's row does and `byte` is
                // already in the coordinate space `deliver_widget_hit` wants.
                //
                // Two arithmetics have stood here. The first added a *column*
                // to the recorded `byte_start`, which agrees with a byte only
                // while every character is one byte and one cell — so a
                // localized label or a non-ASCII value put the caret in the
                // wrong place. The second added the *byte* to `byte_start`
                // and the dispatch subtracted it straight back off: correct,
                // but a round trip through the text projection's rows, which
                // this surface does not have. The event carries no
                // `byte_start` now, so neither is stateable.
                let clicked_byte = byte;
                let slot = match slot {
                    // **The focus half of the press, which the widget's own
                    // hit swallows** — the same statement the `Slot::Pane`
                    // arm below makes, for the same reason. A `hit_node`
                    // press calls `e.stop()`, so `dock::column`'s pointer
                    // surface (the one that raises `UiFact::DockFocus`) never
                    // sees a press that lands *on* a widget. Only a press on
                    // the column's dead space reached it, so clicking the
                    // dock's filter field lit the field up — the plugin got
                    // the hit and moved its own focus key — while the
                    // keyboard stayed in the editor, and everything typed
                    // next went into the buffer behind the dock.
                    //
                    // Before the delivery, not after: `refocus_floating_panel`
                    // fires a `focus` event carrying the panel's *current*
                    // focus key, and the hit is what moves that key to the
                    // widget under the pointer. The other order would focus
                    // the dock and then throw the click's own focus away.
                    crate::view::shell::widgets::Slot::Dock => {
                        if self.dock.as_ref().is_some_and(|f| !f.focused) {
                            self.refocus_floating_panel(crate::app::PanelSlot::Dock);
                        }
                        crate::app::PanelSlot::Dock
                    }
                    crate::view::shell::widgets::Slot::Floating => crate::app::PanelSlot::Floating,
                    // A sidebar section is the dock's case in another column,
                    // down to the applier it shares with `UiFact::SectionFocus`.
                    crate::view::shell::widgets::Slot::Sidebar(i) => {
                        self.focus_sidebar_section(i);
                        crate::app::PanelSlot::Sidebar(i)
                    }
                    // Not a plugin panel: the same `WidgetSpec`s, whose hits
                    // are settings actions rather than a plugin's
                    // `widget_event`.
                    crate::view::shell::widgets::Slot::Settings => {
                        self.settings_widget_hit(&hit, byte, clicks);
                        return;
                    }
                    // The same, one surface in: an entry dialog's fields are
                    // its own, not the page's.
                    crate::view::shell::widgets::Slot::SettingsEntry => {
                        self.settings_entry_widget_hit(&hit, byte, clicks);
                        return;
                    }
                    // The overlay prompt's toolbar: the plugin's panel
                    // `PROMPT_TOOLBAR_PANEL_ID`, and the same dispatch — a
                    // press focuses the control and the kind answers it.
                    crate::view::shell::widgets::Slot::PromptToolbar => {
                        if let Some(panel_key) = self.prompt_toolbar_key() {
                            self.deliver_widget_hit(&panel_key, &hit, clicked_byte);
                        }
                        return;
                    }
                    // A panel mounted into a pane's buffer. It is a plugin
                    // panel like the two above, and the only difference is
                    // where its key comes from: a pane is one buffer, and a
                    // buffer names its panel.
                    crate::view::shell::widgets::Slot::Pane(pane) => {
                        // The focus half of the press, which a widget's own
                        // hit swallows: a `hit_node` press calls `e.stop()`,
                        // so the pane's own surface never sees it and the
                        // keyboard would stay wherever it was. A press no
                        // widget claims reaches that surface and arrives as
                        // `PaneContentPress`, which focuses the pane itself.
                        self.focus_pane(pane);
                        if let Some(panel_key) = self.pane_panel_key(pane) {
                            self.deliver_widget_hit(&panel_key, &hit, clicked_byte);
                            if clicks >= 2 {
                                self.activate_on_double_click(&panel_key, &hit);
                            }
                        }
                        return;
                    }
                };
                if let Some(panel_key) = self.panel(slot).map(|p| p.panel_key.clone()) {
                    self.deliver_widget_hit(&panel_key, &hit, clicked_byte);
                    if clicks >= 2 {
                        self.activate_on_double_click(&panel_key, &hit);
                    }
                }
            }
            UiFact::SettingsItem(idx) => {
                self.dispatch_settings_hit(crate::view::settings::SettingsHit::Item(idx), false);
            }
            // A plugin-drawn overlay (the dock's `⋯` menu) had a press land
            // outside it: the plugin hears `dismiss` on the overlay's key
            // and closes what it drew. Same delivery as every widget event.
            // Only a panel slot can carry one: the others have no plugin to
            // tell, so the layer's dismissal is theirs to ignore.
            UiFact::WidgetOverlayDismiss { slot, key } => {
                use crate::view::shell::widgets::Slot;
                let panel = match slot {
                    Slot::Dock => Some(crate::app::PanelSlot::Dock),
                    Slot::Sidebar(i) => Some(crate::app::PanelSlot::Sidebar(i)),
                    Slot::Floating => Some(crate::app::PanelSlot::Floating),
                    Slot::Pane(_) | Slot::PromptToolbar | Slot::Settings | Slot::SettingsEntry => {
                        None
                    }
                };
                let panel_key = panel.and_then(|p| self.panel(p).map(|p| p.panel_key.clone()));
                if let Some(panel_key) = panel_key {
                    let ev = crate::widgets::WidgetEvent {
                        row_target: false,
                        context_click: false,
                        drag_source: false,
                        widget_key: key,
                        widget_kind: "overlay",
                        payload: serde_json::json!({}),
                        event_type: "dismiss",
                        owner_key: None,
                    };
                    self.deliver_widget_hit(&panel_key, &ev, None);
                }
            }
            // The pop-over's rows report their own hover, because nothing else
            // can: `update_widget_hover` probes the runtime's panel entries
            // and a pop-over is not among them. Stored on the panel beside the
            // hovered widget, which is where every other row-level hover
            // lives, and read back by the dropdown's renderer.
            UiFact::WidgetPopupDismiss { slot } => {
                use crate::view::shell::widgets::Slot;
                match slot {
                    Slot::Settings | Slot::SettingsEntry => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.dropdown_cancel();
                        }
                    }
                    // Closing it *is* toggling it: the runtime owns the open
                    // flag and `dropdown_toggle` is how every other surface
                    // flips it, so the dismissal goes through the same
                    // dispatch rather than reaching into the state map.
                    // A pane-mounted panel has no pop-over yet: its dropdown
                    // rows come with the rest of C.5's second step. The prompt
                    // toolbar's toggles and buttons raise none.
                    Slot::Pane(_) | Slot::PromptToolbar => {}
                    Slot::Dock | Slot::Floating | Slot::Sidebar(_) => {
                        let panel = match slot {
                            Slot::Dock => crate::app::PanelSlot::Dock,
                            Slot::Sidebar(i) => crate::app::PanelSlot::Sidebar(i),
                            _ => crate::app::PanelSlot::Floating,
                        };
                        // **Asked of the spec and the state, not of a field
                        // the last render left.** The dismissal needs one
                        // string — which dropdown is up — and
                        // `dropdown::open_key` answers it through the same
                        // `resolve` the description painted the list from, so
                        // the two cannot name different widgets.
                        let open = self.panel(panel).and_then(|p| {
                            let panel_key = p.panel_key.clone();
                            let st = self.widget_registry.get(&panel_key)?;
                            let key = crate::widgets::kinds::dropdown::open_key(
                                &st.spec,
                                &st.instance_states,
                                &st.focus_key,
                            )?;
                            (!key.is_empty()).then_some((panel_key, key))
                        });
                        if let Some((panel_key, widget_key)) = open {
                            let ev = crate::widgets::WidgetEvent {
                                row_target: false,
                                context_click: false,
                                drag_source: false,
                                widget_key,
                                widget_kind: "dropdown",
                                payload: serde_json::json!({}),
                                event_type: "dropdown_toggle",
                                owner_key: None,
                            };
                            self.deliver_widget_hit(&panel_key, &ev, None);
                        } else if let Some(panel_key) =
                            self.panel(panel).map(|p| p.panel_key.clone())
                        {
                            // No dropdown is up, so it is the focused field's
                            // suggestion list the press landed outside of.
                            self.dismiss_focused_completions(&panel_key);
                        }
                    }
                }
            }
            // **The tree's answer replaces the probe's**, for a panel whose
            // interior the tree describes. Setting the memo is all of it: the
            // description reads `hovered_widget_key`/`hovered_item_key` when
            // it is next built, and the row renderers take the highlight from
            // there — where `update_widget_hover` had to ask the plugin to
            // re-render before the painter could show it.
            // **The tree's ring reporting a landing: one of the deciders of
            // the panel's focus fact, through the same door as every other.**
            //
            // The registry's key is the fact — one writer function
            // (`WidgetRegistry::decide_focus`), reached here for a landing the
            // tree's own traversal made (a Tab, a click), by
            // `set_panel_focus_and_notify` for the host's decisions, and by
            // the plugin's `SetFocusKey`. The tree is the fact's projection:
            // the description marks the widget the fact names, and the
            // library re-settles onto a mark that moved. So a landing the
            // fact already names is the echo of the tree following it, and
            // is a no-op here; a landing it does not name is the ring having
            // moved, and the fact follows.
            //
            // The plugin is told, exactly as `deliver_widget_hit`'s
            // click-to-focus told it, because a plugin that mirrors focus
            // cannot tell a click from a Tab and should not have to.
            // **A press on a markdown document's prose, as a byte of the
            // document.** The run answered `Event::text_byte` from the rows
            // layout shaped, so there is no line and no arena to resolve
            // against: focus the widget if the press did not land on the
            // focused one, put the caret on the byte (extending from the
            // anchor when Shift was held), and remember that the press is
            // live so the run's captured moves extend from here.
            UiFact::WidgetProsePress {
                slot,
                widget,
                byte,
                mods,
            } => {
                // **The pane half of the press, as the `WidgetHit` arm above
                // makes it.** The prose run calls `e.stop()` like any other
                // `hit_node`, so the pane's own pointer surface never sees
                // this press and nothing else moves the *editor's* focus to
                // the split the panel is mounted in. Only the widget focus
                // key moved, so a click on the code tour's description while
                // the file beside it held the keyboard put a caret in the
                // prose and left every keystroke going to the file.
                if let crate::view::shell::widgets::Slot::Pane(pane) = slot {
                    self.focus_pane(pane);
                }
                let Some(pk) = self.panel_key_of_slot(&slot) else {
                    return;
                };
                if self.widget_registry.focus_key(&pk) != Some(widget.as_str()) {
                    self.apply_ui_fact(
                        UiFact::WidgetFocus {
                            slot,
                            widget: widget.clone(),
                        },
                        ev,
                        applied,
                    );
                }
                self.move_prose_caret(&pk, &widget, byte, mods.shift);
                self.prose_drag = Some((pk, widget));
            }
            UiFact::WidgetProseDrag {
                widget,
                byte,
                above,
                ..
            } => {
                let Some((pk, w)) = self.prose_drag.clone() else {
                    return;
                };
                if w != widget {
                    return;
                }
                // Off the run is one of its two ends, and the fact says which:
                // a drag that leaves the last row selects to the document's
                // end, one that leaves the first selects back to its start, as
                // both did in the buffer. Reading `None` as "the end" alone
                // made a drag upward past the top select forward to it.
                let target = match byte {
                    Some(b) => b,
                    None if above => 0,
                    None => self.prose_len(&pk, &w),
                };
                self.move_prose_caret(&pk, &w, target, true);
            }
            UiFact::WidgetProseRelease { .. } => {
                self.prose_drag = None;
            }
            UiFact::WidgetDragStart {
                slot,
                event,
                byte,
                clicks,
            } => {
                // A drag whose release was lost ends here, told as any other
                // end is — otherwise the plugin goes on drawing it.
                self.end_widget_drag();
                if event.widget_kind == "board" {
                    self.board_drag_start(slot, &event);
                }
                self.widget_drag = Some(WidgetDrag {
                    slot,
                    press: event,
                    byte,
                    clicks,
                    strayed: false,
                    target: None,
                    announced: None,
                    on_preview_row: false,
                });
            }
            // A board's card drags are the board's: gaps, not drop rows.
            UiFact::WidgetDragOver { slot, event } if event.widget_kind == "board" => {
                self.board_drag_over(slot, &event);
            }
            UiFact::WidgetDragLeave { slot, event } if event.widget_kind == "board" => {
                self.board_drag_leave(slot, &event);
            }
            UiFact::WidgetDrop { slot, event } if event.widget_kind == "board" => {
                if self.board_drop(slot, &event) {
                    if let Some(drag) = self.widget_drag.clone() {
                        self.apply_ui_fact(drag.into_click(), ev, applied);
                    }
                }
            }
            UiFact::WidgetDragOver { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return;
                }
                let over = row_key(&event).map(str::to_string);
                // A move preview's empty row is there because of where the
                // drag already is: over it, the drag is still there.
                let preview_row = over
                    .as_deref()
                    .is_some_and(crate::app::tree_move_preview::is_preview_row);
                if let Some(d) = self.widget_drag.as_mut() {
                    d.on_preview_row = preview_row;
                    if !preview_row {
                        d.strayed |= row_key(&d.press) != over.as_deref();
                        if d.strayed {
                            d.target = over.clone();
                        }
                    }
                }
                // A card's hover band is the panel's memo; a compact row's is
                // its list's, which takes the drag's hover itself.
                let hover = UiFact::WidgetHover {
                    slot,
                    widget: event.widget_key.clone(),
                    item: over.unwrap_or_default(),
                    entered: true,
                };
                self.apply_ui_fact(hover, ev, applied);
            }
            UiFact::WidgetDragLeave { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return;
                }
                let off = row_key(&event).map(str::to_string);
                if let Some(d) = self.widget_drag.as_mut() {
                    if off
                        .as_deref()
                        .is_some_and(crate::app::tree_move_preview::is_preview_row)
                    {
                        d.on_preview_row = false;
                    } else if d.strayed && d.target == off {
                        d.target = None;
                    }
                }
                let hover = UiFact::WidgetHover {
                    slot,
                    widget: event.widget_key.clone(),
                    item: off.unwrap_or_default(),
                    entered: false,
                };
                self.apply_ui_fact(hover, ev, applied);
            }
            // **Where it landed decides what the drag was.** On another row
            // of the same widget it is a drop, which the plugin hears; back
            // on its own row without having left it, it was a click all
            // along, and the press it deferred is delivered now. Anything
            // else — another widget, its own row after straying — is a drag
            // given up. The drag ends when the tree's does, after this.
            UiFact::WidgetDrop { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return;
                }
                let Some(drag) = self.widget_drag.clone() else {
                    return;
                };
                let (from, to) = (row_key(&drag.press), row_key(&event));
                // Dropped on a move preview's empty row: on where the drag
                // was, which is what that row is showing.
                let to = match to.is_some_and(crate::app::tree_move_preview::is_preview_row) {
                    true => drag.announced.as_deref(),
                    false => to,
                };
                if from == to {
                    if !drag.strayed {
                        self.apply_ui_fact(drag.into_click(), ev, applied);
                    }
                    return;
                }
                let payload = serde_json::json!({
                    "key": from,
                    "target": to,
                    "index": event.payload.get("index"),
                });
                self.fire_drag_event(&drag, "drop", payload);
            }
            UiFact::WidgetFocus { slot, widget } => {
                // **The one slot→panel resolver.** This match was a copy of
                // [`Self::panel_key_of_slot`] with its `Pane` leg missing, so
                // a press that focused a widget in a *pane-mounted* panel —
                // the code tour's prose is one — resolved to no panel and the
                // focus never moved: no caret was painted, and the key
                // handlers that ask what is focused all declined.
                let Some(key) = self.panel_key_of_slot(&slot) else {
                    return;
                };
                if self.widget_registry.focus_key(&key) == Some(widget.as_str()) {
                    return;
                }
                // **Only while it is still true.**
                //
                // This fact is a *gain* the tree fired at some past settle, and
                // gains are queued (`Ui::pending_messages`) until the next
                // input drains them — so a batch can carry two, and the first
                // is a landing the second already superseded. The tree itself
                // is the authority on where focus is *now*: a gain it no longer
                // agrees with describes a frame that has been laid out over,
                // and applying it walks the panel's focus backwards.
                //
                // The dock's `⋯` was that walk. Its press focused the button
                // (click-to-focus), the menu opened and took the keyboard, and
                // the two frames in between queued `dock-menu` and then
                // `menu-pick`. Both landed on the release: `dock-menu` first,
                // which the plugin reads as focus leaving its menu — so the
                // menu closed on the release of the very click that opened it,
                // and only a click fast enough to beat the frames left it up.
                if self.tree_focused_widget_key().is_some_and(|k| k != widget) {
                    return;
                }
                // **Through the same door every other focus move uses.** This
                // wrote `set_focus_key` directly while the comment above
                // claimed the plugin was told, and it was not: the plugin's
                // `focus` event and the kinds' own `on_focus_change` hook —
                // which is how a `Tree` keeps its selected row coherent with
                // focus — both hang off `set_panel_focus_and_notify`, and
                // neither ran for a focus the tree decided. Tab ran them and
                // a click did not.
                self.set_panel_focus_and_notify(&key, widget);
                self.rerender_widget_panel(&key);
            }
            UiFact::WidgetWheel {
                slot,
                widget,
                delta,
            } => {
                use crate::view::shell::widgets::Slot;
                // Only the two plugin-panel slots carry a runtime state map to
                // scroll. The settings dialogs describe their own `Text`s with
                // no completions behind them (`Ctx::plain`'s empty state map),
                // and a pane-mounted panel raises no float yet — the same
                // boundary `WidgetHover` draws, for the same reason.
                let panel = match slot {
                    Slot::Dock => crate::app::PanelSlot::Dock,
                    Slot::Floating => crate::app::PanelSlot::Floating,
                    Slot::Sidebar(i) => crate::app::PanelSlot::Sidebar(i),
                    _ => return,
                };
                let Some(key) = self.panel(panel).map(|p| p.panel_key.clone()) else {
                    return;
                };
                self.wheel_widget_by_key(&key, &widget, delta);
            }
            UiFact::WidgetPan {
                slot,
                widget,
                delta,
            } => {
                use crate::view::shell::widgets::Slot;
                // Every plugin-panel slot, unlike `WidgetWheel`: the panel a
                // sideways notch is aimed at is most often a pane-mounted one
                // (Search & Replace is the case this exists for), and a pane
                // resolves to its panel through its buffer.
                let key = match slot {
                    Slot::Dock => self
                        .panel(crate::app::PanelSlot::Dock)
                        .map(|p| p.panel_key.clone()),
                    Slot::Floating => self
                        .panel(crate::app::PanelSlot::Floating)
                        .map(|p| p.panel_key.clone()),
                    Slot::Sidebar(i) => self
                        .panel(crate::app::PanelSlot::Sidebar(i))
                        .map(|p| p.panel_key.clone()),
                    Slot::Pane(pane) => self.pane_panel_key(pane),
                    // The settings surfaces and the prompt toolbar describe
                    // their own specs with no plugin panel behind them —
                    // nothing to pan.
                    Slot::Settings | Slot::SettingsEntry | Slot::PromptToolbar => None,
                };
                if let Some(key) = key {
                    self.pan_widget_by_key(&key, &widget, delta);
                }
            }
            UiFact::WidgetHover {
                slot,
                widget,
                item,
                entered,
            } => {
                use crate::view::shell::widgets::Slot;
                // **A memo the registry keeps, for a panel with no slot.** The
                // dock and the floating panel have a `Panel` record to write
                // to; the prompt toolbar and a pane-mounted panel do not, and
                // their entry in the registry is the only thing that outlives
                // the frame. The leave rule below is the same for both.
                let entry = match slot {
                    Slot::PromptToolbar => self.prompt_toolbar_key(),
                    // A pane's panel is its buffer's. Nothing here knew that
                    // until the tree described one: `update_widget_hover`
                    // probed the dock and the floating panel and no other
                    // surface, so a mounted panel's rows never lit under the
                    // pointer at all.
                    Slot::Pane(leaf) => self
                        .window_buffer_panes()
                        .into_iter()
                        .find(|(l, _)| *l == leaf)
                        .and_then(|(_, buffer)| {
                            self.widget_registry
                                .panels_for_buffer(buffer)
                                .into_iter()
                                .next()
                        }),
                    _ => None,
                };
                if let Some(key) = entry {
                    let (w, i) = self.widget_registry.hover_keys(&key);
                    let next = match entered {
                        true => Some((widget, item)),
                        false if w == widget && i == item => Some((String::new(), String::new())),
                        false => None,
                    };
                    if let Some((w, i)) = next {
                        if self.widget_registry.set_hover_keys(&key, w, i) {
                            self.shell_description_stale = true;
                        }
                    }
                    return;
                }
                let panel = match slot {
                    Slot::Dock => crate::app::PanelSlot::Dock,
                    Slot::Floating => crate::app::PanelSlot::Floating,
                    // The two surfaces with a `Panel` record of their own;
                    // everything else was answered above.
                    _ => return,
                };
                if let Some(p) = self.panel_mut(panel) {
                    match entered {
                        true => {
                            p.hovered_widget_key = widget;
                            p.hovered_item_key = item;
                        }
                        // Only if it is still the one being left. Enter and
                        // leave are per-node and leaves fire first, so a row
                        // handing the hover to the piece beside it would
                        // otherwise clear what the enter had just set.
                        false if p.hovered_widget_key == widget && p.hovered_item_key == item => {
                            p.hovered_widget_key.clear();
                            p.hovered_item_key.clear();
                        }
                        false => {}
                    }
                }
            }
            // The right press's second half, from a hit the node carried.
            //
            // The re-focus is first for the same reason it is in `DockFocus`
            // and `DockContext`: the un-blur fires a `focus` widget_event, and
            // any mirror of dock-focus state has to update before the menu the
            // press raises reads it.
            UiFact::WidgetContext {
                slot,
                event: hit,
                x,
                y,
            } => {
                use crate::view::shell::widgets::Slot;
                let panel = match slot {
                    Slot::Dock => crate::app::PanelSlot::Dock,
                    Slot::Floating => crate::app::PanelSlot::Floating,
                    Slot::Sidebar(i) => crate::app::PanelSlot::Sidebar(i),
                    // The settings dialog's rows raise no plugin menu.
                    _ => return,
                };
                if panel == crate::app::PanelSlot::Dock
                    && self.dock.as_ref().is_some_and(|f| !f.focused)
                {
                    self.refocus_floating_panel(crate::app::PanelSlot::Dock);
                }
                if let crate::app::PanelSlot::Sidebar(i) = panel {
                    self.focus_sidebar_section(i);
                }
                self.fire_widget_context(panel, &hit, x, y);
            }
            UiFact::WidgetPopupHover { slot, index } => {
                use crate::view::shell::widgets::Slot;
                let now = index.map(|i| i.to_string()).unwrap_or_default();
                match slot {
                    // The settings dialog renders its controls itself, with no
                    // panel behind them, so its pop-over's hover lives on the
                    // settings state beside the rest of its hover.
                    Slot::Settings | Slot::SettingsEntry => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.hovered_popup_row = now;
                        }
                    }
                    // As above: no pop-over on a pane-mounted panel yet, and
                    // none on the prompt toolbar.
                    Slot::Pane(_) | Slot::PromptToolbar => {}
                    Slot::Dock | Slot::Floating | Slot::Sidebar(_) => {
                        let panel = match slot {
                            Slot::Dock => crate::app::PanelSlot::Dock,
                            Slot::Sidebar(i) => crate::app::PanelSlot::Sidebar(i),
                            _ => crate::app::PanelSlot::Floating,
                        };
                        let panel_key = match self.panel(panel) {
                            Some(p) if p.hovered_popup_row != now => p.panel_key.clone(),
                            _ => return,
                        };
                        if let Some(p) = self.panel_mut(panel) {
                            p.hovered_popup_row = now;
                        }
                        self.rerender_widget_panel(&panel_key);
                    }
                }
            }
            UiFact::SettingsItemHover(idx) => {
                if let Some(s) = self.settings_state.as_mut() {
                    s.hover_hit = idx.map(crate::view::settings::SettingsHit::Item);
                }
            }
            UiFact::SettingsInherit(idx) => {
                self.dispatch_settings_hit(
                    crate::view::settings::SettingsHit::ControlInherit(idx),
                    false,
                );
            }
            UiFact::SettingsInheritHover(idx) => {
                if let Some(s) = self.settings_state.as_mut() {
                    s.hover_hit = Some(crate::view::settings::SettingsHit::ControlInherit(idx));
                }
            }
            UiFact::SettingsEntryItem(idx) => self.entry_dialog_select_item(idx),
            UiFact::SettingsEntryItemHover(idx) => {
                if let Some(d) = self
                    .settings_state
                    .as_mut()
                    .and_then(|s| s.entry_dialog_mut())
                {
                    d.hover_item = idx;
                }
            }
            UiFact::SettingsEntryButton(i) => {
                let kind = self
                    .settings_state
                    .as_ref()
                    .and_then(|s| s.entry_dialog())
                    .map(|d| Self::entry_button_kind(d, i));
                if let Some(kind) = kind {
                    self.entry_dialog_activate_button(kind);
                }
            }
            UiFact::SettingsEntryButtonHover(i) => {
                if let Some(d) = self
                    .settings_state
                    .as_mut()
                    .and_then(|s| s.entry_dialog_mut())
                {
                    d.hover_button = i;
                }
            }
            UiFact::SettingsEntryFieldAction(item, action) => {
                self.entry_dialog_field_action(item, action);
            }
            UiFact::SettingsSearchResult(idx) => {
                self.dispatch_settings_hit(
                    crate::view::settings::SettingsHit::SearchResult(idx),
                    false,
                );
            }
            UiFact::PanelClosed => {
                self.dismiss_floating_panel_with_cancel(crate::app::PanelSlot::Floating);
            }
            UiFact::StatusBarClicked(id) => {
                // The id→behaviour table is unchanged and stays where it is
                // (`chrome::status_bar`); what the tree replaced is finding
                // *which* element the pointer was over.
                if let Err(e) = self.dispatch_status_bar_click(id) {
                    tracing::warn!("status bar click failed: {e}");
                }
            }
            UiFact::StatusBarTokenClicked(key) => self.fire_status_bar_token_click(&key),
            // The tab strip. The strip is a node per pane; what is *inside* it
            // is the tab renderer's layout, hit-tested against what it
            // recorded — so these arms are the box handlers, minus the box.
            // A pane's tabs. Each is a node that names itself, so what
            // used to be `handle_click_tab_bar` — a hit test over the tab
            // renderer's recorded rectangles, then a match on what it found
            // — is the match alone.
            UiFact::PaneTabPress { pane, target, x, y } => {
                self.press_tab(pane, target, (x, y));
            }
            UiFact::PaneTabClose { pane, target } => self.close_tab_button(pane, target),
            UiFact::PaneTabMenu { pane, target, x, y } => {
                self.open_tab_context_menu(pane, target, x, y);
            }
            // The drag rides the pointer capture the tab's press took: every
            // move comes back to the tab's node until the release, so the
            // `PointerGrab::TabDrag` flag the legacy walk read on each motion
            // report has nothing left to route.
            UiFact::PaneTabDrag { x, y } => {
                if let Err(e) = self.handle_tab_drag(x, y) {
                    tracing::warn!("tab drag failed: {e}");
                }
            }
            UiFact::PaneTabDrop => self.finish_tab_drag(),
            UiFact::PaneNewTab { pane, x, y } => self.new_tab_button(pane, x, y),
            // The two strip buttons. They carry no coordinates: each is a node
            // that knows its pane, so what used to be a scan of two recorded
            // rect lists is the dispatch itself.
            UiFact::PaneMaximize(pane) => self.maximize_split_button(pane),
            UiFact::PaneClose(pane) => self.close_split_button(pane),
            UiFact::PaneTabsWheel { pane, x, y, delta } => {
                self.dismiss_transient_popups();
                self.active_window().wheel_plugin_hook(x, y, delta);
                self.pan_pane_tab_strip(pane, delta);
            }
            UiFact::PaneTabsPan { pane, delta } => self.pan_pane_tab_strip(pane, delta),
            UiFact::PaneContentPress {
                pane,
                byte,
                x,
                y,
                clicks,
                mods,
            } => {
                let mods = crate::view::shell::input::crossterm_mods(mods);
                // **A press no widget claimed, on a page whose focus follows
                // its reader, is where the reader now is.** It is the same
                // gesture as a movement key and gets the same two halves: the
                // reader moves, and focus follows it — to nothing, when the
                // row carries no control, which is the point. A press *on* a
                // control never reaches here, because the control took it.
                self.press_moved_the_page_reader(pane, x, y);
                if let Err(e) = self.press_pane_content(pane, byte, x, y, clicks, mods) {
                    tracing::warn!("pane content click failed: {e}");
                }
            }
            UiFact::PaneContentAuxPress {
                pane,
                byte,
                x,
                y,
                button,
                mods,
            } => {
                let button = match button {
                    fresh_ui::MouseButton::Left => "left",
                    fresh_ui::MouseButton::Right => "right",
                    fresh_ui::MouseButton::Middle => "middle",
                };
                let mods = crate::view::shell::input::crossterm_mods(mods);
                self.aux_press_pane_content(pane, byte, x, y, button, mods);
            }
            // **The content leaf holds the pointer its press captured.** A
            // move is the drag the press armed, if any — the buffer's text
            // selection, a live terminal grid's selection intent, the
            // terminal's own forwarding — decided from what the press set up
            // rather than by a grab ranked in the legacy walk.
            UiFact::PaneContentDrag { pane, x, y } => {
                if let Err(e) = self.drag_pane_content(pane, x, y) {
                    tracing::warn!("pane content drag failed: {e}");
                }
            }
            UiFact::PaneContentRelease { pane } => self.release_pane_content(pane),
            UiFact::PromptInputPress { byte } => {
                if let Some(p) = self.active_window_mut().prompt.as_mut() {
                    p.set_cursor_byte(byte);
                }
            }
            // A pane's scrollbars, and its wheel. Every one of these took a
            // `(col, row)` and asked each pane's recorded rectangle in turn
            // whether it contained the point; the node says which pane, and
            // what stays looked up is the bar's own geometry — the thumb's
            // extent is a read of the scroll state at paint time.
            UiFact::PaneScrollbarPress { pane, axis, x, y } => {
                let r = match axis {
                    fresh_ui::Axis::Vertical => self.handle_click_scrollbar(pane, x, y),
                    fresh_ui::Axis::Horizontal => {
                        self.handle_click_horizontal_scrollbar(pane, x, y)
                    }
                };
                if let Some(Err(e)) = r {
                    tracing::warn!("scrollbar click failed: {e}");
                }
            }
            UiFact::PaneScrollbarHover(at) => {
                self.shell_hover = at.and_then(|(pane, row)| self.scrollbar_hover(pane, row));
            }
            // **The bar captured the pointer, so this is its move.** Whether
            // it means a drag is state this side holds: a bar's `Move` fires
            // on a bare hover too, and then the vertical one's job is the
            // highlight that follows the pointer between thumb and track.
            //
            // What this replaces is `chrome::pointer_grab` reading
            // `mouse_state.dragging_scrollbar` on every event to decide whose
            // drag it was, ranked against nine other flags.
            UiFact::PaneScrollbarDrag { pane, axis, x, y } => {
                let dragging = matches!(
                    (&self.active_window().mouse_state.drag, axis),
                    (
                        Some(PointerDrag::VerticalScrollbar { .. }),
                        fresh_ui::Axis::Vertical
                    ) | (
                        Some(PointerDrag::HorizontalScrollbar { .. }),
                        fresh_ui::Axis::Horizontal
                    )
                );
                if !dragging {
                    if axis == fresh_ui::Axis::Vertical {
                        self.shell_hover = self.scrollbar_hover(pane, y);
                    }
                    return;
                }
                let r = match axis {
                    fresh_ui::Axis::Vertical => self.handle_vscrollbar_drag(x, y),
                    fresh_ui::Axis::Horizontal => self.handle_hscrollbar_drag(x, y),
                };
                if let Err(e) = r {
                    tracing::warn!("scrollbar drag failed: {e}");
                }
            }
            // The finalizer the blanket clear used to run for this grab. The
            // release is the captured bar's, so it never reaches that walk.
            UiFact::PaneScrollbarRelease { .. } => self.active_window_mut().mouse_state.drag = None,
            UiFact::PaneWheel { pane, x, y, delta } => {
                // A live terminal that asked for the mouse gets the notch —
                // the same gate the content's press asks, for the same reason.
                // The child scrolls by its own rule, one report per notch, so
                // this says so, and the notch's other lines are not walked.
                if self.pane_content_took_wheel(x, y) {
                    applied.wheel_forwarded = true;
                    return;
                }
                // A plugin's panel inside the pane's content scrolls itself:
                // its lists are viewports the library chains the notch into
                // before this fact is ever emitted, and a panel that shows
                // everything hands the notch on to the pane, which is what
                // reaches here.
                let Some(buffer_id) = self.active_window().pane_buffer(pane) else {
                    return;
                };
                self.dismiss_transient_popups();
                self.active_window().wheel_plugin_hook(x, y, delta);
                // Only a wheel over a pane changes that terminal's
                // live/scrollback state; panning the tab strip or the explorer
                // leaves a live terminal streaming.
                if self.active_window().focused_terminal_live()
                    && self.active_window().effective_active_split() == pane
                {
                    // The live grid already is the bottom: a wheel-down has
                    // nowhere to go, and parking the terminal in a frozen
                    // snapshot for it would stop it following output.
                    if delta >= 0 {
                        return;
                    }
                    self.enter_terminal_scrollback();
                } else {
                    // Scrolling a drag-parked scrollback view is reading it:
                    // the visit is explicit now (no-op otherwise).
                    self.active_window_mut()
                        .set_split_terminal_drag_scrollback(pane, buffer_id, false);
                }
                self.active_window_mut()
                    .scroll_split_surface(pane, buffer_id, delta);
                if delta > 0 {
                    self.resume_terminal_at_scrollback_end(pane, buffer_id);
                }
            }
            UiFact::PanePan { pane, delta } => {
                let (x, y) = ev.at;
                if self.pane_content_took_wheel(x, y) {
                    return;
                }
                let Some(buffer_id) = self.active_window().pane_buffer(pane) else {
                    return;
                };
                if let Err(e) = self
                    .active_window_mut()
                    .pan_split_horizontal(pane, buffer_id, delta)
                {
                    tracing::warn!("pane pan failed: {e}");
                }
            }
            UiFact::ClearTabMenus => {
                let w = self.active_window_mut();
                w.new_tab_menu = None;
                w.close_split_menu = None;
                w.tab_context_menu = None;
            }
            UiFact::MenuNav(step) => self.menu_nav(step),
            UiFact::CloseContextMenu => {
                self.active_window_mut().close_context_menus();
            }
            UiFact::HighlightContextMenuItem(idx) => {
                if let Some(core) = self.active_window_mut().context_menu_core_mut() {
                    core.highlighted = idx;
                }
            }
            UiFact::StepContextMenu(step) => {
                use crate::view::shell::msg::MenuStep;
                if let Some(core) = self.active_window_mut().context_menu_core_mut() {
                    match step {
                        MenuStep::Prev => core.prev_item(),
                        MenuStep::Next => core.next_item(),
                    }
                }
            }
            UiFact::ActivateContextMenuItem(idx) => {
                // The same two steps the old click handler took: move the
                // highlight, then activate through the path Enter uses.
                let Some((kind, _)) = self.active_window().open_context_menu() else {
                    return;
                };
                if let Some(core) = self.active_window_mut().context_menu_core_mut() {
                    core.highlighted = idx;
                }
                if let Err(e) = self.activate_highlighted_context_menu(kind) {
                    tracing::warn!("context menu activation failed: {e}");
                }
            }

            UiFact::Hover(target) => {
                // The tree says where the pointer is; the existing reaction
                // says what the menu does about it. Both halves of the old
                // walk, minus the walk.
                let target = match target {
                    // `MenuDropdownItem` names the menu it belongs to, and a
                    // row cannot know that — the tree is built per frame while
                    // the open menu changes under it. Fill it in here, where
                    // the answer lives.
                    Some(crate::app::types::HoverTarget::MenuDropdownItem(_, item)) => self
                        .menu_state
                        .active_menu
                        .map(|m| crate::app::types::HoverTarget::MenuDropdownItem(m, item)),
                    other => other,
                };
                let old = self.shell_hover.clone();
                self.shell_hover = target.clone();
                if old == target {
                    return;
                }
                // **Every reaction, and each one called by name.** The tree
                // says where the pointer is; what each surface does about it
                // stays with that surface. Calling `menu_hover_reaction`
                // directly and nothing else once dropped two surfaces that had
                // *also* migrated — the explorer's git-status tooltip
                // (`FileExplorerStatusIndicator`) and the status bar's
                // indicator styling — and the registry that replaced that call
                // then dropped the menu's, because its trait method had a
                // `false` default body and the menu had not written one. Two
                // surfaces react. Both are named here, so a reaction that is
                // not run is a name that does not resolve.
                //
                // The pointer cell the reactions want is the one the fact
                // arrived at; a hover fact is always produced by a pointer
                // event, and the event's own facts are where that position is.
                // A reaction that changed state — a submenu opened under the
                // pointer — is a change the next input's routing reads, and
                // the hover fact itself is transient: this is where it says so.
                // `|`, not `||`: both reactions run. One surface answering
                // "yes, that changed something" must not decide whether the
                // other is offered the move at all — that early return is the
                // bug the central ladder had.
                let (col, row) = ev.at;
                let changed = self.menu_hover_reaction(target.as_ref())
                    | self.explorer_hover_reaction(old.as_ref(), target.as_ref(), col, row);
                if changed {
                    self.shell_description_stale = true;
                }
            }
            UiFact::MenuBarPress { index } => {
                // `open_before` is what the menu was showing when this pointer
                // event *arrived*, before the layer's dismissal closed it. A
                // toggle needs that: by the time any message is applied the
                // menu is already shut, so asking now would always answer "not
                // open" and reopen what the press was meant to close.
                if ev.menu_open_before == Some(index) {
                    self.close_menu_with_auto_hide();
                } else {
                    self.active_window_mut().on_editor_focus_lost();
                    self.menu_state.open_menu(index);
                }
            }
            // -- file explorer ---------------------------------------------
            UiFact::ExplorerRowPress {
                index,
                segment,
                clicks,
            } => {
                // The press is also the lift: the row took the pointer, so
                // remember what it took in case the pointer leaves. A drag
                // whose release was lost ends here rather than leaking into
                // this one.
                let pending_toggle = self.explorer_row_pressed(index, segment.clone(), clicks);
                self.explorer_drag = Some(ExplorerDrag {
                    index,
                    segment,
                    strayed: false,
                    target: None,
                    over: None,
                    pending_toggle,
                });
            }
            UiFact::ExplorerRowContext {
                index,
                segment,
                x,
                y,
            } => self.explorer_row_context(index, segment, x, y),
            UiFact::ExplorerBodyContext { x, y } => self.explorer_body_context(x, y),
            // Focus, and nothing else: a press that reached the panel's own
            // box hit no row, so there is nothing to select or open. This is
            // the half of `handle_file_explorer_click` that ran before it
            // resolved a row.
            UiFact::ExplorerBodyPress => self.take_focus_for_file_explorer(),
            UiFact::PopupSelect(i) => self.select_popup_item(i),
            UiFact::PopupKey(k) => self.popup_key(k),
            UiFact::PopupDismissTransient => self.dismiss_transient_popups(),
            // The card's query input has the keyboard back — the ring
            // wrapped off the toolbar's last control. The toolbar's controls
            // are the toolbar panel's, so their presses and landings arrive
            // as `WidgetHit` and `WidgetFocus` on `Slot::PromptToolbar`.
            UiFact::CardInputFocus => self.release_prompt_toolbar_focus(),
            UiFact::CardPreviewScroll(delta) => {
                self.active_window_mut()
                    .scroll_overlay_preview_by_lines(delta);
            }
            // What a press inside a popup's text *means*. The tree said where
            // it landed, in the content's own coordinates; this is the rest of
            // `handle_click_buffer_popups` — a link if one is there, and the
            // start of a selection otherwise. Finding B is the reason it is
            // still here: the library says where selecting is meaningful and
            // holds no selection model.
            UiFact::PopupTextPress { line, col } => {
                let link = self
                    .active_state()
                    .popups
                    .top()
                    .and_then(|p| p.link_at_position(col, line));
                if let Some(url) = link {
                    #[cfg(feature = "runtime")]
                    match open::that(&url) {
                        Err(e) => self.set_status_message(format!("Failed to open URL: {e}")),
                        Ok(()) => self.set_status_message(format!("Opening: {url}")),
                    }
                    #[cfg(not(feature = "runtime"))]
                    let _ = url;
                    return;
                }
                if let Some(popup) = self.active_state_mut().popups.top_mut() {
                    popup.start_selection(line, col);
                }
            }
            UiFact::PopupTextDrag { line, col } => {
                if let Some(popup) = self.active_state_mut().popups.top_mut() {
                    popup.extend_selection(line, col);
                }
            }
            // The list row knew its own index; both of these used to be a
            // coordinate hit-test that resolved one.
            UiFact::SuggestionSelect(i) => {
                if let Some(Err(e)) = self.select_suggestion(i) {
                    tracing::warn!("suggestion select failed: {e}");
                }
            }
            UiFact::SuggestionConfirm(i) => {
                if let Some(Err(e)) = self.confirm_suggestion(i) {
                    tracing::warn!("suggestion confirm failed: {e}");
                }
            }
            UiFact::ExplorerRowDragOver { index, segment } => {
                let Some(dest) = self.explorer_drop_dir(index, segment.as_deref()) else {
                    return;
                };
                let Some((lifted, lifted_segment)) = self
                    .explorer_drag
                    .as_ref()
                    .map(|d| (d.index, d.segment.clone()))
                else {
                    return;
                };
                // A hover that would move nothing does not make the gesture a
                // drag: the directory the entry already lives in, the entry
                // itself, or anywhere inside it. The last two are why this is
                // not just "somewhere else" — a *directory* row's own drop
                // target is itself, so a press on one and the smallest wobble
                // would otherwise read as a drag and swallow the click.
                let lifted_path = self.explorer_entry_path(lifted, lifted_segment.as_deref());
                let strayed = lifted_path.is_some_and(|path| {
                    Some(dest.as_path()) != path.parent()
                        && dest != path
                        && !dest.starts_with(&path)
                });
                let over = self.explorer_entry_path(index, None);
                if let Some(drag) = self.explorer_drag.as_mut() {
                    drag.strayed |= strayed;
                    drag.target = strayed.then_some(dest);
                    drag.over = over;
                }
            }
            UiFact::ExplorerRowDragLeave => {
                if let Some(drag) = self.explorer_drag.as_mut() {
                    drag.target = None;
                }
            }
            UiFact::ExplorerRowDrop { index, segment } => {
                // Released without ever straying: the press that lifted it
                // already selected and opened, so the only thing left is the
                // directory toggle the press held back — and only for a
                // release in the place it was pressed, which is what makes
                // the gesture a click rather than a drag that came home.
                if !self.explorer_drag.as_ref().is_some_and(|d| d.strayed) {
                    let clicked = self.explorer_drag.as_ref().is_some_and(|d| {
                        d.pending_toggle && d.index == index && d.segment == segment
                    });
                    if clicked {
                        self.file_explorer_toggle_expand();
                    }
                    return;
                }
                if let Some(dest) = self.explorer_drop_dir(index, segment.as_deref()) {
                    self.explorer_drop_into(&dest);
                }
            }
            UiFact::ExplorerClose => self.toggle_file_explorer(),
            UiFact::ExplorerRefresh => self.file_explorer_refresh(),
            // A section header's press, move and release, and the two things
            // the header does besides dividing. See `app::sidebar`.
            UiFact::SectionResizeBegin { index, y } => {
                self.begin_sidebar_section_drag(index, y);
            }
            UiFact::SectionToggle { index } => self.toggle_sidebar_section(index),
            UiFact::SectionClose { index } => self.close_sidebar_section(index),
            UiFact::SectionFocus { index } => self.focus_sidebar_section(index),
            UiFact::SidebarBlur => self.blur_sidebar_panels(),
            UiFact::ExplorerResizeBegin { x, .. } => {
                let start_width = self.active_window().file_explorer_width;
                self.active_window_mut().mouse_state.drag = Some(PointerDrag::ExplorerBorder {
                    press_x: x,
                    start_width,
                });
            }
            // The dock's column, all four of its gestures. Each body is the
            // arm `chrome::Dock::on_pointer` ran; what is gone is the pair of
            // boxes that decided *which* arm, and the insertion-order rule
            // that put the grip above the column.
            // A press on the column's dead space: focus it, and nothing else.
            // The re-focus fires a `focus` widget_event, and any mirror of
            // dock-focus state has to update before whatever the press goes on
            // to do — which is why it was first here while `DockPress` still
            // carried a cell into the runtime's own hit test.
            UiFact::DockFocus => {
                if self.dock.as_ref().is_some_and(|f| !f.focused) {
                    self.refocus_floating_panel(crate::app::PanelSlot::Dock);
                }
            }
            // **The cell is no longer read, and the menu no longer comes from
            // here.** This used to refocus and then probe the runtime's boxes
            // at `(x, y)` to raise the plugin's context menu. The widget's own
            // node carries the `WidgetEvent` now, so `UiFact::WidgetContext` has
            // already raised it by the time this runs — what is left of the
            // right press is the focus it takes, which is the half that was
            // never about geometry.
            UiFact::DockContext { .. } => {
                if self.dock.as_ref().is_some_and(|f| !f.focused) {
                    self.refocus_floating_panel(crate::app::PanelSlot::Dock);
                }
            }
            // The memo the overlay scrollbar reads. It is a memo rather than
            // a value derived where it is used because the *other* thing that
            // reveals the bar is a deadline (`scrollbar_flash_until`), and the
            // two have to be one answer by the time the description is built.
            UiFact::DockHover(over) => {
                if let Some(d) = self.dock.as_mut() {
                    d.scrollbar_zone_hovered = over;
                }
            }
            UiFact::DockResizeBegin => self.dock_resizing = true,
            // **The grip captured the pointer, so this is its move.** The
            // ladder these three replace read `chrome::pointer_grab` on every
            // event to decide whose drag it was; the node says so.
            //
            // A grip's `Move` only fires while it holds the pointer, so a
            // bare hover never arrives here. Each arm still reads its own
            // gesture's state, because that state carries what the drag
            // needs (the press and the width or ratio it started from); a
            // move with none, after the state was lost, does nothing.
            UiFact::GripDrag { which, x, y } => {
                use crate::view::shell::msg::Grip;
                match which {
                    Grip::DockWidth if self.dock_resizing => self.handle_dock_resize_drag(x),
                    Grip::Separator => {
                        if let Some(PointerDrag::Separator(drag)) =
                            self.active_window().mouse_state.drag
                        {
                            if let Err(e) = self.handle_separator_drag(x, y, drag) {
                                tracing::warn!("separator drag failed: {e}");
                            }
                        }
                    }
                    Grip::ExplorerWidth => {
                        if let Err(e) = self.handle_file_explorer_border_drag(x) {
                            tracing::warn!("explorer width drag failed: {e}");
                        }
                    }
                    Grip::SectionDivider(_) => self.drag_sidebar_section(y),
                    Grip::DockWidth => {}
                }
            }
            UiFact::GripRelease { which } => {
                use crate::view::shell::msg::Grip;
                match which {
                    // End a dock-resize drag. The width itself landed in
                    // `dock_width` with every step of the drag (so the
                    // responsive re-fit never snapped it back); the release
                    // is when it is worth a write to disk.
                    Grip::DockWidth => {
                        self.dock_resizing = false;
                        self.persist_dock_width();
                    }
                    // A finished separator drag changed the ratios, so the
                    // frame reflows through the one layout funnel.
                    Grip::Separator => {
                        self.active_window_mut().mouse_state.drag = None;
                        self.relayout();
                    }
                    Grip::ExplorerWidth => self.active_window_mut().mouse_state.drag = None,
                    // A release where the press landed is a click, and a click
                    // on a header toggles the section; either way the drag is
                    // over and the rows it set stay set.
                    Grip::SectionDivider(_) => self.end_sidebar_section_drag(),
                }
            }
            UiFact::PanelKeyboard { slot, held } => self.panel_keyboard_changed(slot, held),
            UiFact::DockBlur => {
                if self.dock.as_ref().is_some_and(|f| f.focused) {
                    self.blur_floating_panel(crate::app::PanelSlot::Dock);
                }
            }
            // A split divider. The node is the container, so there is no hit
            // test: `handle_click_split_separator` walked a recorded list of
            // separator rectangles comparing the click against each in turn,
            // to arrive at the identity the node already had. The press also
            // records the whole gesture in one value, which the release
            // takes; a container with no ratio to move records nothing.
            UiFact::SeparatorPress {
                container,
                direction,
                x,
                y,
            } => {
                let ratio = self
                    .active_window_mut()
                    .split_manager_mut()
                    .get_ratio(container.into())
                    .or_else(|| self.grouped_split_ratio(container));
                self.active_window_mut().mouse_state.drag = ratio.map(|start_ratio| {
                    PointerDrag::Separator(crate::app::types::SeparatorDrag {
                        container,
                        direction,
                        press: (x, y),
                        start_ratio,
                    })
                });
            }
            UiFact::SeparatorHover(at) => {
                // The tree's field, not the walk's. The walk runs after this on
                // the same event and finds nothing under a divider cell — it
                // would store `None` straight over the answer. See
                // `Editor::hovered`.
                self.shell_hover =
                    at.map(|(id, dir)| crate::app::types::HoverTarget::SplitSeparator(id, dir));
            }
            // A full-screen modal has the pointer. Which one is the tree's
            // answer — `Modality::Exclusive`, where a capture band offered
            // itself in rank order and stopped at the first taker — and what
            // the event means is the modal's, because its controls are
            // rectangles its own painter recorded.
            // **The editor's dialogs answer for themselves.** Five of the ten
            // rectangles its painter recorded were these three boxes' fields
            // and buttons, and the mouse arm behind them was a chain of
            // `point_in_rect` against each. What is left here is what the
            // press *meant*, which was always the editor's own business.
            // A row of the editor's table. Selecting is the whole of it, and
            // a section heading toggles as well — which is what the arm did
            // once it had worked out which row was under the cell.
            UiFact::KeybindingRow(i) => {
                if let Some(e) = self.keybinding_editor.as_mut() {
                    if i < e.display_rows.len() {
                        e.select(i);
                        if e.selected_is_section_header() {
                            e.toggle_section_at_selected();
                        }
                    }
                }
            }
            // **The settings dialogs' buttons.** The arm behind them recomputed
            // the painter's layout to find which one a cell was on, with the
            // comment "must match `render_confirm_dialog`" beside the copy.
            // Now the button is a node and this is only what it means.
            UiFact::SettingsDialog(t) => {
                use crate::view::shell::settings::Target;
                match t {
                    Target::Confirm(0) => self.save_settings_and_close(),
                    Target::Confirm(1) => self.discard_settings_and_close(),
                    Target::Confirm(_) => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.showing_confirm_dialog = false;
                        }
                    }
                    // The reset prompt's two, which the keyboard's `Enter` arm
                    // spells the same way.
                    Target::Reset(0) => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.discard_changes();
                            s.showing_reset_dialog = false;
                        }
                    }
                    Target::Reset(_) => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.showing_reset_dialog = false;
                        }
                    }
                    // An entry dialog's two prompts, spelled the way their
                    // `Enter` arms are. Both had no mouse at all before this.
                    Target::EntryDiscard(i) => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.showing_entry_discard_confirm = false;
                            if i == 1 {
                                s.close_entry_dialog();
                            }
                        }
                    }
                    Target::EntryDelete(i) => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.showing_entry_delete_confirm = false;
                            if i == 1 {
                                s.delete_entry_dialog();
                            }
                        }
                    }
                }
            }
            UiFact::SettingsDialogHover(t) => {
                use crate::view::shell::settings::Target;
                if let Some(s) = self.settings_state.as_mut() {
                    s.confirm_dialog_hover = match t {
                        Some(Target::Confirm(i)) => Some(i),
                        _ => None,
                    };
                    s.reset_dialog_hover = match t {
                        Some(Target::Reset(i)) => Some(i),
                        _ => None,
                    };
                }
            }
            // **The footer's five buttons.** Each was a rectangle the painter
            // filed and `SettingsLayout::hit_test` compared a cell against.
            // The category tree's three answers. Each body is the arm
            // `handle_settings_mouse` ran for the matching `SettingsHit`;
            // what is gone is the five families of rectangle that decided
            // *which* arm, and the walk over them.
            UiFact::SettingsCategory(idx) => self.settings_select_category(idx),
            UiFact::SettingsStripCategory(idx) => self.settings_pick_category(idx),
            UiFact::SettingsCategorySection(cat, section) => {
                self.settings_jump_to_section(cat, section)
            }
            // **The tree's own keys, arriving as what they mean.** The eight
            // arms behind this are the eight `handle_categories_input` still
            // has: one implementation (`SettingsState::tree_key`), reached
            // from the node that holds focus, or from the dispatcher for a
            // key that arrives without the tree in front of it.
            UiFact::SettingsTree(k) => {
                if let Some(s) = self.settings_state.as_mut() {
                    s.tree_key(k);
                }
            }
            // **The tree's ring reporting a landing on one of the dialog's
            // stops: one decider of the dialog's focus fact, through the same
            // door as every other.** A landing the fact already names is the
            // echo of the tree following the description's mark, and is a
            // no-op; one it does not name is the ring having moved — a Tab,
            // a press — and the fact follows.
            UiFact::SettingsFocus(f) => {
                use crate::view::settings::state::FocusTarget;
                use crate::view::shell::settings::Focus;
                let target = match f {
                    Focus::Categories => FocusTarget::Categories,
                    Focus::Card(i) => FocusTarget::Card(i),
                    Focus::Button(b) => FocusTarget::Footer(b.index()),
                };
                if let Some(s) = self.settings_state.as_mut() {
                    if s.focus_target() != target {
                        s.focus_on(target);
                        self.shell_description_stale = true;
                    }
                }
            }
            UiFact::SettingsSearchStep(forward) => {
                if let Some(s) = self.settings_state.as_mut() {
                    match forward {
                        true => s.search_next(),
                        false => s.search_prev(),
                    }
                }
            }
            UiFact::SettingsClearCategory => {
                if let Some(s) = self.settings_state.as_mut() {
                    s.clear_current_category();
                }
            }
            UiFact::SettingsButton(b) => {
                use crate::view::shell::settings::Button;
                match b {
                    Button::Layer => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.cycle_target_layer();
                        }
                    }
                    Button::Save => self.close_settings(true),
                    Button::Cancel => {
                        if let Some(s) = self.settings_state.as_mut() {
                            match s.has_changes() {
                                true => {
                                    s.showing_confirm_dialog = true;
                                    s.confirm_dialog_selection = 0;
                                }
                                false => s.visible = false,
                            }
                        }
                    }
                    Button::Reset => {
                        if let Some(s) = self.settings_state.as_mut() {
                            s.reset_current_to_default();
                        }
                    }
                    Button::Edit => {
                        if let Some(layer) = self.settings_state.as_ref().map(|s| s.target_layer) {
                            // Best-effort: the file may not exist yet.
                            #[allow(clippy::let_underscore_must_use)]
                            let _ = self.open_config_file(layer);
                        }
                    }
                }
            }
            UiFact::SettingsButtonHover(b) => {
                use crate::view::settings::hit::SettingsHit;
                use crate::view::shell::settings::Button;
                if let Some(s) = self.settings_state.as_mut() {
                    s.hover_hit = b.map(|b| match b {
                        Button::Layer => SettingsHit::LayerButton,
                        Button::Reset => SettingsHit::ResetButton,
                        Button::Save => SettingsHit::SaveButton,
                        Button::Cancel => SettingsHit::CancelButton,
                        Button::Edit => SettingsHit::EditButton,
                    });
                }
            }
            UiFact::KeybindingSearch => {
                if let Some(e) = self.keybinding_editor.as_mut() {
                    e.start_search();
                }
            }
            UiFact::KeybindingDialog(t) => {
                use crate::view::shell::keybinding::Target;
                let Some(mut e) = self.keybinding_editor.take() else {
                    return;
                };
                match t {
                    Target::KeyField | Target::ActionField | Target::ContextField => {
                        use crate::app::keybinding_editor::EditMode;
                        if let Some(d) = e.edit_dialog.as_mut() {
                            let (area, mode) = match t {
                                Target::KeyField => (0, EditMode::RecordingKey),
                                Target::ActionField => (1, EditMode::EditingAction),
                                _ => (2, EditMode::EditingContext),
                            };
                            d.focus_area = area;
                            d.mode = mode;
                        }
                    }
                    Target::Save => {
                        if let Some(err) = e.apply_edit_dialog() {
                            self.set_status_message(err);
                        }
                    }
                    Target::Cancel => e.edit_dialog = None,
                    Target::ConfirmSave => {
                        self.save_keybinding_editor_changes(&e);
                        return;
                    }
                    Target::ConfirmDiscard => {
                        self.set_status_message("Keybinding editor closed".to_string());
                        return;
                    }
                    Target::ConfirmCancel => e.showing_confirm_dialog = false,
                }
                self.keybinding_editor = Some(e);
            }
            // **Which surface a key belongs to is containment; what it means
            // is the surface's.** Each of these had a `ChromeComponent`
            // offering it every key in `layer_rank` order; the layer owns the
            // keyboard, focus is inside it, and a key nothing inside answered
            // arrives here.
            UiFact::ModalKey(slot) => {
                use crate::view::shell::modal::KeySlot;
                let Some(ev) = self.shell_key_event else {
                    return;
                };
                match slot {
                    // A key the dialog's dispatcher answered may have moved
                    // its focus fact; the tree learns of it on the next
                    // layout, which the stale mark brings forward for a key
                    // that follows in the same batch.
                    KeySlot::Settings => {
                        self.dispatch_settings_key(&ev);
                        self.shell_description_stale = true;
                    }
                    KeySlot::KeybindingEditor => {
                        let _ = self.handle_keybinding_editor_input(&ev);
                    }
                    KeySlot::Calibration => {
                        let _ = self.handle_calibration_input(&ev);
                    }
                    KeySlot::WorkspaceTrust => {
                        let _ = self.handle_workspace_trust_key(&ev);
                    }
                    KeySlot::Confirm => {
                        self.handle_confirm_dialog_key(&ev);
                    }
                }
            }
            // **The prompt: the same seam, and the claim it completes.**
            //
            // `ModalKey` above can be a plain effect because a modal swallows
            // what its interior ignores — the tree already claimed the key
            // when it routed it there. The prompt's layer is
            // `Modality::Focus` instead: it confines the keyboard so nothing
            // else takes a keystroke ahead of it, and hands back what
            // `dispatch_prompt_key` declines, which is how the file browser's
            // `Alt+H` and quick-open's `Ctrl+P` still reach their bindings.
            // `Some` — including `Some(Ignored)`, which is how the
            // query-replace confirm prompt consumes every key — is the
            // prompt taking it.
            UiFact::PromptKey => {
                let Some(ev) = self.shell_key_event else {
                    return;
                };
                // A key the prompt takes is the query input's. Raised from a
                // focused toolbar control (`overlay_prompt::toolbar_band`'s
                // capture rule — the arrows, paging, typing), it hands the
                // keyboard back to the input along with the key.
                self.release_prompt_toolbar_focus();
                // `None` is the prompt declining, and a declined key is the
                // editor's — resolved in the `Prompt` context the focus chain
                // still names, which is how the file browser's toggles reach
                // their bindings.
                if self.dispatch_prompt_key(&ev).is_none() {
                    self.hand_key_to_editor(ev);
                }
            }
            // **A focused plugin panel: the same declining seam.** Its
            // interior is `dispatch_floating_widget_key`, which hands back a
            // shortcut the panel does not bind — a blurred dock and ordinary
            // keybinding resolution — so the layer confines the keyboard
            // without swallowing, and the claim is completed here.
            // **The editor's own keyboard, reached through the tree.** The
            // active pane's content or the explorer's header held focus and
            // claimed the key; what it resolves to — the popup keys, the
            // mode's bindings, a composite's routing, a chord, the resolver
            // in the context the chain names — is the base dispatcher's, and
            // this is the only way into it.
            UiFact::PaneKey { .. } | UiFact::SidebarKey => {
                if let Some(ev) = self.shell_key_event {
                    self.hand_key_to_editor(ev);
                }
            }
            UiFact::PanelKey(slot) => {
                use crate::view::shell::widgets::Slot;
                let Some(ev) = self.shell_key_event else {
                    return;
                };
                let slot = match slot {
                    Slot::Dock => crate::app::PanelSlot::Dock,
                    Slot::Floating => crate::app::PanelSlot::Floating,
                    Slot::Sidebar(i) => crate::app::PanelSlot::Sidebar(i),
                    // The settings surfaces reuse the widget vocabulary but
                    // are not panels and never raise this layer.
                    Slot::Settings | Slot::SettingsEntry => return,
                    // The prompt toolbar's controls answer their own keys —
                    // Space and Enter on a toggle — and what they decline is
                    // the prompt's, the route the card's input row takes.
                    Slot::PromptToolbar => {
                        if !self.dispatch_prompt_toolbar_key(ev.code, ev.modifiers)
                            && self.dispatch_prompt_key(&ev).is_none()
                        {
                            self.hand_key_to_editor(ev);
                        }
                        return;
                    }
                    // A pane-mounted panel: the key the mode did not bind (the
                    // keymap on its interior answered those) goes to its
                    // widgets exactly as a dock's does — the focused list
                    // steps, the focused field types — and what they decline
                    // is the buffer's own route: the mode's text input,
                    // chords, keybinding resolution, as it always was.
                    Slot::Pane(leaf) => {
                        let taken = match self.pane_panel_key(leaf) {
                            Some(pk) => self.dispatch_pane_panel_key(&pk, ev.code, ev.modifiers),
                            None => false,
                        };
                        if !taken {
                            self.hand_key_to_editor(ev);
                        }
                        return;
                    }
                };
                // **A panel that does not own the keyboard answers for
                // nothing.**
                //
                // The fallback that raises this fact is on the panel's
                // *interior* (`panel::interior`), which is in the tree
                // whenever the panel is described; the layer that makes the
                // panel the keyboard's owner (`panel::keys_layer`) is declared
                // only while it is focused. The two part company when focus is
                // *restored* into a blurred panel — `apply_autofocus` puts it
                // back where it was when a scope opened, and the host may have
                // blurred the panel in between. Closing the command palette
                // did exactly that: focus went back to the dock button it had
                // come from, and every keystroke after that went to the dock
                // instead of the buffer the palette had been opened over.
                //
                // Asked of the host because that is where the fact lives —
                // `FloatingWidgetState::focused`, the same one `Frame`'s
                // `dock_keys` / `panel_keys` read to declare the layer. A
                // `false` here is a decline, so the key carries on to the
                // editor's own pipeline exactly as it did before the panel was
                // described.
                if !self.panel(slot).is_some_and(|p| p.focused) {
                    self.hand_key_to_editor(ev);
                    return;
                }
                // **The focus toggle is resolved ahead of the panel.** A
                // focused dock swallows keys in the dispatch below, so the
                // global toggle (default Alt+O) could never hand focus back
                // to the editor once you had dived in. Only the blur-out
                // direction needs this — focusing a blurred dock is ordinary
                // keybinding resolution, because the editor owns the keyboard
                // then.
                if slot == crate::app::PanelSlot::Dock {
                    let ctx = self.get_key_context();
                    let resolved = self.keybindings.read().ok().map(|kb| kb.resolve(&ev, ctx));
                    if matches!(
                        resolved,
                        Some(crate::input::keybindings::Action::ToggleDockFocus)
                    ) {
                        if let Err(e) =
                            self.handle_action(crate::input::keybindings::Action::ToggleDockFocus)
                        {
                            tracing::warn!("dock focus toggle failed: {e}");
                        }
                        return;
                    }
                }
                // The same for a sidebar section and the cycle that leaves it:
                // resolved ahead of the panel, or the blur-and-fall-through
                // would cycle from the editor rather than from the section.
                if let crate::app::PanelSlot::Sidebar(_) = slot {
                    let ctx = self.get_key_context();
                    let resolved = self.keybindings.read().ok().map(|kb| kb.resolve(&ev, ctx));
                    match resolved {
                        Some(crate::input::keybindings::Action::FocusNextSidebarSection) => {
                            self.focus_next_sidebar_section();
                            return;
                        }
                        Some(crate::input::keybindings::Action::FocusPrevSidebarSection) => {
                            self.focus_prev_sidebar_section();
                            return;
                        }
                        _ => {}
                    }
                }
                // A `false` here is the interior declining —
                // `BlurUnconsumed` from the router, which has just blurred
                // the panel — and a declined key is the editor's: it goes on
                // to the editor's own resolution, over a tree that now says
                // the pane behind the panel has the keyboard.
                if !self.dispatch_floating_widget_key(slot, ev.code, ev.modifiers) {
                    self.hand_key_to_editor(ev);
                }
            }
            // The workspace-trust prompt. Each body is an arm of
            // `handle_workspace_trust_mouse`, which the capture band reached
            // with a raw `MouseEvent` and a hand-written hit test over four
            // recorded rectangles.
            //
            // **Selecting is not consenting.** A click moves the selection and
            // leaves the prompt up; `[ OK ]` commits. Accepting on click made
            // "Trust folder & Allow Tooling" a one-click grant of execution
            // rights on a security prompt, with no chance to read the option
            // before committing to it.
            UiFact::TrustSelect(i) => self.set_workspace_trust_selection(i),
            UiFact::TrustConfirm => {
                let idx = self.current_workspace_trust_selection();
                self.confirm_workspace_trust(idx);
            }
            UiFact::TrustSecondary => self.decline_workspace_trust(),
            // A button on the confirmation modal. One press is the answer —
            // see `UiFact::ConfirmChoose`.
            UiFact::ConfirmChoose(i) => self.confirm_dialog_choose(i),
            UiFact::ConfirmHover(i) => self.confirm_dialog_hover(i),
            // The inspector. Dismissing it is the same statement three
            // places used to make: an outside-press guard returning
            // `PassAfter`, an `on_key` that cleared the field and returned
            // `None`, and the popup's own opacity in between.
            // The file-open dialog. Each control names itself; the
            // coordinate facts, the painter's recorded spans and the hit
            // tests that resolved one against the other are gone.
            UiFact::BrowserToggle(t) => match t {
                crate::app::file_open::Toggle::ShowHidden => self.file_open_toggle_hidden(),
                crate::app::file_open::Toggle::DetectEncoding => {
                    self.file_open_toggle_detect_encoding()
                }
            },
            UiFact::BrowserShortcut(i) => self.file_open_press_shortcut(i),
            UiFact::BrowserNavigation => {
                if let Some(state) = &mut self.active_window_mut().file_open_state {
                    state.active_section = crate::app::file_open::FileOpenSection::Navigation;
                }
            }
            UiFact::BrowserSort(mode) => self.file_open_toggle_sort(mode),
            UiFact::BrowserSelect(i) => self.file_open_select_entry(i),
            UiFact::BrowserActivate(i) => self.file_open_activate_entry(i),
            UiFact::ThemeInfoDismiss => self.active_window_mut().theme_info_popup = None,
            UiFact::ThemeInspect { x, y } => {
                if let Err(e) = self.show_theme_info_popup(x, y) {
                    tracing::warn!("theme inspect failed: {e}");
                }
            }
            UiFact::ThemeInfoOpenEditor => {
                let key = self
                    .active_window()
                    .theme_info_popup
                    .as_ref()
                    .and_then(|p| p.info.fg_key.clone().or_else(|| p.info.bg_key.clone()));
                self.active_window_mut().theme_info_popup = None;
                if let Some(key) = key {
                    self.fire_theme_inspect_hook(key);
                }
            }
            UiFact::ThemeInfoButtonHover(on) => {
                self.shell_hover = on.then_some(crate::app::types::HoverTarget::ThemeInfoButton);
            }
            UiFact::ExplorerWheel { delta, x, y } => {
                // The panel's own reactions to the wheel, unchanged from the
                // chrome component's `on_wheel`: the plugin hook — the
                // position it reports is the pointer's, which the tree
                // carries on the event — and the popup dismissal. The window
                // itself is moved by the library and arrives as the fact
                // below.
                self.dismiss_transient_popups();
                self.active_window().wheel_plugin_hook(x, y, delta);
            }
            UiFact::ExplorerScrollTo(offset) => {
                // The window counts a drop preview's empty rows; the model
                // does not.
                let offset = self.explorer_window_row(offset);
                self.active_window_mut().scroll_file_explorer_to(offset);
            }

            UiFact::MenuItemClick { depth, index } => {
                let Some(active) = self.menu_state.active_menu else {
                    return;
                };
                let menus: Vec<crate::config::Menu> = self
                    .menus
                    .menus
                    .iter()
                    .chain(self.menu_state.plugin_menus.iter())
                    .cloned()
                    .collect();
                let Some(menu) = menus.get(active) else {
                    return;
                };
                match self.activate_menu_item(depth, index, menu) {
                    Ok(Err(e)) | Err(e) => {
                        tracing::warn!("menu item activation failed: {e}")
                    }
                    Ok(Ok(())) => {}
                }
            }
            UiFact::CloseMenu => {
                if self.menu_state.active_menu.is_some() {
                    self.close_menu_with_auto_hide();
                }
            }
        }
    }
}

#[cfg(test)]
mod shell_theme_tests {
    use super::shell_theme::{literal, names, pair, resolve, Attrs, Ink, Paint};
    use ratatui::style::{Color, Modifier};

    fn theme() -> crate::view::theme::Theme {
        crate::view::theme::Theme::from_json(r#"{"name":"test"}"#)
            .expect("a theme of nothing but defaults")
    }

    /// **A block caret is an attribute the grammar has to carry.** A form
    /// control on a modal overlay draws its caret as one reverse-video cell —
    /// there is no hardware cursor to place there — and a word the grammar
    /// does not know is dropped on the way in, so the caret simply did not
    /// appear. Reading is forgiving on purpose; that is exactly why the word
    /// has to exist.
    #[test]
    fn a_reversed_cell_survives_the_written_form_and_reaches_the_style() {
        let ink = Ink::keys("editor.fg", "editor.bg").plus(Attrs::REVERSED);
        let written = ink.to_string();
        assert!(written.ends_with("+reversed"), "{written:?}");
        assert_eq!(Ink::parse(&written), Some(ink));
        let style = resolve(&written, &theme());
        assert!(
            style
                .add_modifier
                .contains(ratatui::style::Modifier::REVERSED),
            "the caret's cell reverses: {style:?}"
        );
    }

    /// **What is written is what is read.** The name is a serialisation, so
    /// the only thing that makes it safe to keep passing strings through
    /// `fresh-ui` is that the round trip is lossless — including for the parts
    /// the string form used to lose.
    #[test]
    fn an_ink_survives_the_written_form() {
        for ink in [
            Ink::keys("editor.fg", "editor.bg"),
            Ink::keys("editor.fg", "editor.bg").plus(Attrs::BOLD | Attrs::DIM),
            Ink::new(
                Paint::Lit(Color::Rgb(126, 231, 135)),
                Paint::key("editor.bg"),
            ),
            Ink::new(Paint::key("editor.fg"), Paint::Lit(Color::Indexed(42)))
                .plus(Attrs::UNDERLINE),
            Ink::new(Paint::Lit(Color::Yellow), Paint::Lit(Color::Black))
                .plus(Attrs::ITALIC | Attrs::STRIKETHROUGH),
            Ink::keys("editor.fg", "editor.bg").plus(Attrs::REVERSED),
        ] {
            let written = ink.to_string();
            assert_eq!(
                Ink::parse(&written),
                Some(ink.clone()),
                "{written:?} did not read back"
            );
        }
    }

    /// **Swapping one half leaves the other alone — attributes included.**
    ///
    /// This is the divergence the type exists to remove. The string form had
    /// two spellings of "layer something over this name" and they disagreed:
    /// swapping a background re-spliced the `+attrs` tail back on while setting
    /// attributes dropped it, so a plugin span that named both a background and
    /// an attribute silently un-dimmed a disabled suggestion row.
    #[test]
    fn layering_over_an_ink_keeps_what_it_does_not_mention() {
        let row = Ink::keys("ui.suggestion_fg", "ui.suggestion_bg").plus(Attrs::DIM);
        let both = row
            .clone()
            .with_bg(Paint::key("ui.menu_hover_bg"))
            .plus(Attrs::BOLD);
        assert_eq!(both.fg, row.fg, "the foreground was not mentioned");
        assert!(both.attrs.contains(Attrs::DIM), "the row's dim survived");
        assert!(both.attrs.contains(Attrs::BOLD), "the span's bold applied");
    }

    /// A word the grammar does not know is dropped rather than failing the
    /// whole name: the alternative turns one typo into a surface painted in
    /// the editor's plain ground. Nothing can *write* such a word — [`Attrs`]
    /// has five constants and no other constructor — so this is the reading
    /// half being forgiving, not the writing half being loose.
    #[test]
    fn a_background_keys_attributes_reach_the_style() {
        // Every key may carry attributes, a background key included.
        let mut t = theme();
        t.set_modifier_key("ui.status_bar_bg", Modifier::UNDERLINED);
        t.set_modifier_key("ui.status_bar_fg", Modifier::BOLD);
        let style = resolve(&pair("ui.status_bar_fg", "ui.status_bar_bg"), &t);
        assert!(style
            .add_modifier
            .contains(Modifier::BOLD | Modifier::UNDERLINED));
        assert_eq!(style.bg, Some(t.status_bar_bg));
    }

    #[test]
    fn an_unknown_attribute_is_dropped_not_fatal() {
        let ink = Ink::parse("editor.fg/editor.bg+bold+wobble").expect("the pair is readable");
        assert_eq!(ink.attrs, Attrs::BOLD);
        assert_eq!(
            resolve("editor.fg/editor.bg+wobble", &theme()).fg,
            Some(theme().editor_fg)
        );
    }

    /// **A plugin's key that the theme does not know leaves the rest of the
    /// run alone.** `Ink::style` is all-or-nothing, so before `Paint::Asked`
    /// existed one such name — `git_history.ts` colours commit hashes
    /// `syntax.number`, which no theme has ever had — dropped the whole run to
    /// the editor's plain ground, and tripped `resolve`'s assertion on the way
    /// past. The painter's behaviour was to leave the row's own foreground in
    /// place, and that is what this reproduces.
    #[test]
    fn a_plugin_key_the_theme_does_not_know_falls_back_to_what_was_under_it() {
        let t = theme();
        let asked = |k: &str| {
            Ink::new(
                Paint::asked(k.to_string(), Paint::key("ui.suggestion_fg")),
                Paint::key("ui.suggestion_bg"),
            )
        };
        let unknown = asked("syntax.no_such_category");
        let style = resolve(&unknown.to_string(), &t);
        assert_eq!(
            style.fg,
            Some(t.suggestion_fg),
            "an unknown plugin key leaves the row's own foreground"
        );
        assert_eq!(
            style.bg,
            Some(t.suggestion_bg),
            "and does not take the background down with it"
        );

        // One the theme *does* know still wins over what is under it.
        let known = asked("syntax.keyword");
        assert_eq!(resolve(&known.to_string(), &t).fg, Some(t.syntax_keyword));

        // And the whole thing survives the written form, fallback included.
        for ink in [unknown, known] {
            let written = ink.to_string();
            assert_eq!(
                Ink::parse(&written),
                Some(ink),
                "{written:?} did not read back"
            );
        }
    }

    /// A literal has no name by construction, and the inspector should say so
    /// rather than attributing a plugin's colour to a theme entry.
    #[test]
    fn a_literal_half_reports_no_name() {
        let ink = Ink::new(Paint::Lit(Color::Rgb(1, 2, 3)), Paint::key("editor.bg"));
        assert_eq!(ink.names(), (None, Some("editor.bg")));
        let (fg, bg) = names(&ink.to_string());
        assert_eq!((fg, bg), (None, Some("editor.bg".to_string())));
    }

    /// **Every colour round-trips.** The literal form exists because a plugin's
    /// colour arrives already resolved, with no key to name it; it is only
    /// honest if it loses nothing.
    ///
    /// It did lose something. An earlier version answered `editor.fg` for
    /// anything that was not `Color::Rgb`, and theme colours are frequently one
    /// of the sixteen names — `file_status_modified_fg` is `Yellow` in the
    /// built-in dark theme — so every plugin-decorated row in the file explorer
    /// silently painted in the panel's ordinary ink instead of its status
    /// colour. Nothing failed; it just looked undecorated.
    #[test]
    fn a_faded_half_round_trips_and_blends_toward_its_ground() {
        let ink = Ink::new(
            Paint::mix(
                Paint::Lit(Color::Rgb(200, 100, 0)),
                Paint::key("editor.bg"),
                50,
            ),
            Paint::key("editor.bg"),
        );
        let written = ink.to_string();
        assert_eq!(Ink::parse(&written), Some(ink), "{written}");
        let toward = Paint::Lit(Color::Rgb(0, 0, 0));
        let half = Paint::mix(Paint::Lit(Color::Rgb(200, 100, 0)), toward, 50);
        assert_eq!(half.color(&theme()), Some(Color::Rgb(100, 50, 0)));
    }

    #[test]
    fn a_literal_colour_survives_the_round_trip() {
        let theme = crate::view::theme::Theme::from_json(r#"{"name":"test"}"#)
            .expect("a theme of nothing but defaults");
        for c in [
            Color::Rgb(126, 231, 135),
            Color::Rgb(0, 0, 0),
            Color::Yellow,
            Color::LightMagenta,
            Color::Black,
            Color::White,
            Color::Reset,
            Color::Indexed(0),
            Color::Indexed(42),
            Color::Indexed(255),
        ] {
            let style = resolve(&pair(&literal(c), "editor.bg"), &theme);
            assert_eq!(style.fg, Some(c), "{c:?} did not survive {:?}", literal(c));
        }
    }

    /// A literal composes with the rest of the grammar, so a plugin colour can
    /// still be bold or underlined.
    #[test]
    fn a_literal_composes_with_attributes() {
        use ratatui::style::Modifier;
        let theme = crate::view::theme::Theme::from_json(r#"{"name":"test"}"#)
            .expect("a theme of nothing but defaults");
        let style = resolve("#7ee787/editor.bg+bold", &theme);
        assert_eq!(style.fg, Some(Color::Rgb(126, 231, 135)));
        assert!(style.add_modifier.contains(Modifier::BOLD));
    }

    /// A malformed literal falls back to the editor's ground rather than to a
    /// colour nobody asked for.
    #[test]
    fn a_malformed_literal_falls_back() {
        let theme = crate::view::theme::Theme::from_json(r#"{"name":"test"}"#)
            .expect("a theme of nothing but defaults");
        for bad in [
            "#zzzzzz/editor.bg",
            "#12345/editor.bg",
            "#NotAColour/editor.bg",
        ] {
            let style = resolve(bad, &theme);
            assert_eq!(style.fg, Some(theme.editor_fg), "{bad}");
        }
    }
}
