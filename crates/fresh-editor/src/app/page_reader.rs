//! A page's reader, written once for every host.
//!
//! A page (`WidgetPanelOptions::page`) is a panel mounted in a pane with one
//! host-owned window over the whole of its content; with
//! `focusFollowsCursor`, a reader walks it: the reader is a place in the
//! page's content (a row, and a display column), the window follows it, and
//! the keyboard points at whatever control the reader stands on. What the
//! reader is, how it meets the tree's geometry (the regions controls occupy,
//! where one is seated, where a Tab ring starts from it, where a press puts
//! it) and how it and focus follow each other is the same whoever hosts the
//! page, so it is written here, as the provided methods of [`PageReader`].
//!
//! What differs is where the reader's place comes from and where it is
//! reported: the editor's page reads the caret of the buffer its pane
//! mirrors (`Editor::page_follows_caret`) and seats that caret when the
//! reader moves; a host serving a client whose buffer holds the mirror is
//! told the caret by the client and tells it where to seat it. Those are the
//! glue methods.

use crate::app::panel_host::PanelHost;
use crate::widgets::PanelKey;
use std::rc::Rc;

/// The reader of the pages a [`PanelHost`] hosts. See the module doc.
pub(crate) trait PageReader: PanelHost {
    // ------------------------------------------------------------------
    // Required: the host's glue.
    // ------------------------------------------------------------------

    /// The page's window: the anchor its viewport is bound to, born with the
    /// panel and dropped with it. `None` for a panel that is not a page.
    fn page_anchor(&self, panel_key: &PanelKey) -> Option<Rc<fresh_ui::behavior::Anchor>>;
    /// Where the reader is, as `(content row, display column)`.
    fn page_reading(&self, panel_key: &PanelKey) -> Option<(u32, u16)>;
    fn set_page_reading(&mut self, panel_key: &PanelKey, at: (u32, u16));
    /// The reader moved to `at`: the caret it is reported by is seated
    /// there, taking the selection with it when `extend`.
    fn seat_page_caret(&mut self, panel_key: &PanelKey, at: (u32, u16), extend: bool);

    // ------------------------------------------------------------------
    // Provided: the reader.
    // ------------------------------------------------------------------

    /// The page's viewport element, from the anchor bound to it.
    ///
    /// The anchor **is** the host's handle on that window (§3.5), so it is
    /// also the only name the host has for the element: the description keys
    /// the widgets inside the page, not the viewport around them.
    fn page_viewport(&self, panel_key: &PanelKey) -> Option<fresh_ui::ElementId> {
        self.page_anchor(panel_key)?.target()
    }

    /// Whether `panel_key` is a page whose focus follows its reader.
    fn page_follows_reader(&self, panel_key: &PanelKey) -> bool {
        self.widget_registry()
            .get(panel_key)
            .is_some_and(|p| p.page && p.focus_follows_cursor)
    }

    /// **The reader landed at `at`**, wherever the caret it is read from
    /// went: an arrow key, a page key, a click on the text, an edit.
    ///
    /// The page's job is to *read* where that caret ended up: bring its row
    /// into the window, draw the caret there, and point the keyboard at
    /// whatever control the row carries.
    fn page_reader_at(&mut self, panel_key: &PanelKey, at: (u32, u16)) {
        if self.page_reading(panel_key) == Some(at) {
            return;
        }
        let follows = self
            .widget_registry()
            .get(panel_key)
            .is_some_and(|p| p.focus_follows_cursor);
        // **A page with no reader still follows one.** `focusFollowsCursor`
        // decides whether the caret is *drawn* and whether focus is seated on
        // its row; the window follows the caret either way, because a page
        // whose text scrolled away from the cursor it reports in the status
        // bar is a page that has lost its place.
        if follows {
            self.set_page_reading(panel_key, at);
        }
        if let Some(anchor) = self.page_anchor(panel_key) {
            anchor.reveal(at.0);
        }
        self.mark_description_stale();
        if follows {
            self.sync_widget_focus_to_reading_row(panel_key);
        }
    }

    /// An editor action a page answers for itself, applied to its window.
    ///
    /// **The page does not re-bind anything.** Its keys are the editor's —
    /// resolved once, by the one resolver, against the user's own keymap —
    /// and this is the short list of *actions* whose subject is the window
    /// rather than a buffer's cursor.
    ///
    /// Returns whether the action was the page's.
    fn page_window_action(
        &mut self,
        panel_key: &PanelKey,
        action: &crate::input::keybindings::Action,
    ) -> bool {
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
        let Some(anchor) = self.page_anchor(panel_key) else {
            return false;
        };
        match step {
            Step::Rows(n) => anchor.scroll_by(n),
            Step::Pages(n) => anchor.scroll_by_pages(n),
        }
        self.mark_description_stale();
        consumed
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
    fn page_widget_spans(&self, panel_key: &PanelKey) -> Vec<(u32, u16, u16, u16, String)> {
        let (Some(ui), Some(vp)) = (self.panel_ui(panel_key), self.page_viewport(panel_key)) else {
            return Vec::new();
        };
        let Some(interior) = self.panel_interior(ui, panel_key) else {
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
    /// **Which is why the reading column is a display column**: the spans
    /// come off the laid-out tree, so a byte column would put the reader two
    /// columns right of where they are on any row whose frame is drawn in box
    /// glyphs — exactly the rows the controls are in.
    ///
    /// Nested spans are decided innermost-first (narrowest, ties leftmost): a
    /// card's own key covers every row it occupies, and a control inside it is
    /// the more specific answer for the cells it covers.
    ///
    /// An empty string is an answer, not the absence of one: a reader on a row
    /// with no control at all means *nothing* is focused, and a caller that
    /// read it as "leave focus alone" would keep the last Tab's target armed
    /// under an Enter aimed at prose.
    fn page_focus_target_at(&self, panel_key: &PanelKey, row: u32, col: u16) -> String {
        let mut best: Option<(u16, u16, String)> = None;
        for (top, rows, start, width, key) in self.page_widget_spans(panel_key) {
            if row < top || row >= top + rows.max(1) as u32 {
                continue;
            }
            if !column_covers(start, width, col) {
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
    fn page_anchor_of_widget(&self, panel_key: &PanelKey, key: &str) -> Option<(u32, u16)> {
        let ui = self.panel_ui(panel_key)?;
        let vp = self.page_viewport(panel_key)?;
        let interior = self.panel_interior(ui, panel_key)?;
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
    fn seat_reading_row_on_focused_widget(&mut self, panel_key: &PanelKey, new_key: &str) {
        if new_key.is_empty() {
            return;
        }
        if !self
            .widget_registry()
            .get(panel_key)
            .is_some_and(|p| p.focus_follows_cursor)
        {
            return;
        }
        // The spans are read off the tree, so the tree has to carry the panel
        // as it is now.
        self.lay_out_if_stale();
        if let Some((row, col)) = self.page_reading(panel_key) {
            if self.page_focus_target_at(panel_key, row, col) == new_key {
                return;
            }
        }
        let Some(at) = self.page_anchor_of_widget(panel_key, new_key) else {
            return;
        };
        self.move_page_reader(panel_key, at, false);
    }

    /// Where a Tab ring should start when nothing is focused and the reader is
    /// where they are, on a page whose focus follows its reader: the first
    /// focusable at or after that point in the ring's own order (`forward`),
    /// or the last at or before it. Wraps. `None` on any other panel.
    ///
    /// The order is the tree's traversal order, and so is the geometry, so
    /// "before the reader" is asked and answered in one place.
    fn page_ring_seed(&self, panel_key: &PanelKey, forward: bool) -> Option<String> {
        if !self.page_follows_reader(panel_key) {
            return None;
        }
        let at = self.page_reading(panel_key)?;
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

    /// Point `(x, y)` of the tree as a point in the page's own content, or
    /// `None` when the point is outside its window — unless `clamp`, which
    /// pins it to the nearest cell inside instead, because a drag that leaves
    /// the window is still a drag to the end of what it crossed.
    ///
    /// The same conversion `page_widget_spans` does, in the other direction.
    fn page_point_at(
        &self,
        panel_key: &PanelKey,
        x: u16,
        y: u16,
        clamp: bool,
    ) -> Option<(u32, u16)> {
        let (ui, vp) = (self.panel_ui(panel_key)?, self.page_viewport(panel_key)?);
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

    /// **A press no widget claimed, on a page whose focus follows its reader,
    /// is where the reader now is.** It is the same gesture as a movement key
    /// and gets the same two halves: the reader moves, and focus follows it —
    /// to nothing, when the row carries no control, which is the point. A
    /// press *on* a control never reaches here, because the control took it.
    ///
    /// Returns whether the press was on the page's window: it is also the
    /// anchor of a selection the pointer may go on to sweep
    /// ([`Self::page_swept_to`]).
    fn page_pressed_at(&mut self, panel_key: &PanelKey, x: u16, y: u16) -> bool {
        if !self.page_follows_reader(panel_key) {
            return false;
        }
        let Some(at) = self.page_point_at(panel_key, x, y, false) else {
            return false;
        };
        self.move_page_reader(panel_key, at, false);
        self.sync_widget_focus_to_reading_row(panel_key);
        true
    }

    /// A move of the pointer the page's press captured: the selection grows
    /// to wherever it is now.
    ///
    /// Deliberately not `sync_widget_focus_to_reading_row`: a sweep across
    /// the page is a statement about its text, and arming every control it
    /// crosses under Enter is not part of it.
    fn page_swept_to(&mut self, panel_key: &PanelKey, x: u16, y: u16) {
        let Some(at) = self.page_point_at(panel_key, x, y, true) else {
            return;
        };
        self.move_page_reader(panel_key, at, true);
    }

    /// Put the reader at `at` and bring that row into the window, saying
    /// whether the caret it seats takes the selection with it: a drag over
    /// the page is one gesture from its press, so every move of it extends
    /// from where the press left the anchor.
    ///
    /// The reveal is minimal, which is what following is: a Tab between two
    /// controls of one card must not move the page under them.
    fn move_page_reader(&mut self, panel_key: &PanelKey, at: (u32, u16), extend: bool) {
        self.set_page_reading(panel_key, at);
        if let Some(anchor) = self.page_anchor(panel_key) {
            anchor.reveal(at.0);
        }
        self.seat_page_caret(panel_key, at, extend);
        self.mark_description_stale();
    }

    /// The other direction: the reader has landed somewhere on a
    /// `focusFollowsCursor` page, so focus goes to whatever focusable widget is
    /// on that row — or to nothing, when the row carries none.
    ///
    /// Clearing is the half that matters most. Without it a movement key leaves
    /// the last Tab's target armed under Enter, three cards up and off screen:
    /// the reader is looking at one thing and the keyboard is pointed at
    /// another.
    fn sync_widget_focus_to_reading_row(&mut self, panel_key: &PanelKey) {
        let Some((row, col)) = self.page_reading(panel_key) else {
            return;
        };
        let next = self.page_focus_target_at(panel_key, row, col);
        if self.widget_registry().focus_key(panel_key) == Some(next.as_str()) {
            return;
        }
        self.set_panel_focus_and_notify(panel_key, next);
        // The focus marker is painted by the render, so the panel has to
        // repaint for the move to be visible at all.
        self.rerender_widget_panel(panel_key);
    }
}

/// Does a span running `[start, start + width)` cover `col`?
///
/// A zero-width span covers nothing, which is what a zero-width node is:
/// a marker, not a place.
fn column_covers(start: u16, width: u16, col: u16) -> bool {
    col >= start && col < start.saturating_add(width)
}

/// The display column a byte offset sits at within `line`.
///
/// The page's rows are text and its spans are cells, and these two are where
/// the one becomes the other. A byte column is what a buffer cursor is; a
/// display column is what the tree laid out, what a press lands on, and what
/// a selection is washed across.
pub(crate) fn display_col_of(line: &str, byte: usize) -> u16 {
    // The shared helper, which walks grapheme clusters: a cell holds a
    // cluster, and summing codepoints gave a base character plus `U+FE0F` one
    // column where it is drawn in two — so every column after such a sequence
    // on a page row was one cell left of where the tree laid it out, which a
    // press and a selection band then read back (issue #3956).
    crate::primitives::display_width::visual_column_at_byte(line, byte).min(u16::MAX as usize)
        as u16
}

/// The byte offset at display column `col` of `line` — the start of the
/// grapheme cluster covering that cell, and the line's length past its end.
///
/// The inverse of [`display_col_of`], and the shared helper behind it is what
/// the buffer's own press handling uses, so a press on either half of a wide
/// glyph lands on the glyph rather than between its codepoints. Measuring
/// codepoints here answered with the cell after such a glyph instead
/// (issue #3956).
pub(crate) fn byte_at_display_col(line: &str, col: u16) -> usize {
    crate::primitives::display_width::grapheme_byte_at_visual_column(line, col as usize)
}

/// The most bands a selection is washed over a page in. A whole-page
/// selection is thousands of rows and a handful of them are on screen; the
/// cap is a guard against a pathological description, not a limit anyone
/// can reach by selecting.
pub(crate) const MAX_SELECTION_BANDS: usize = 8192;

/// A selection over a page's rows as bands of display columns, one per
/// content row it covers — what the description washes over the page. The
/// selection runs from `(row, byte in row)` `from` to `to`; `line(row)` is
/// the row's text. At most `max` bands are pushed onto `bands`; whether that
/// many were.
///
/// **A row inside the selection is selected past its own text**, by the one
/// column that stands for the line break it took — the same shape the
/// buffer painter gives a multi-line selection.
pub(crate) fn selection_bands(
    line: impl Fn(usize) -> String,
    from: (usize, usize),
    to: (usize, usize),
    max: usize,
    bands: &mut Vec<(u32, u16, u16)>,
) -> bool {
    let ((first, start), (last, end)) = (from, to);
    for row in first..=last {
        if bands.len() >= max {
            return true;
        }
        let text = line(row);
        let from = match row == first {
            true => display_col_of(&text, start),
            false => 0,
        };
        let to = match row == last {
            true => display_col_of(&text, end),
            false => display_col_of(&text, text.len()).saturating_add(1),
        };
        if to > from {
            bands.push((row as u32, from, to));
        }
    }
    bands.len() >= max
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A page row's byte↔column pair measures cells, and a cell holds a
    /// grapheme cluster. Summing codepoints gave a base character plus
    /// `U+FE0F` one column where it is drawn in two, so every column after
    /// such a sequence was a cell left of where the tree laid it out — a press
    /// named the wrong byte and a selection band washed the wrong cells
    /// (issue #3956). The natively-wide `U+1F600` is the control.
    #[test]
    fn the_column_pair_measures_an_emoji_presentation_sequence_at_two_columns() {
        for (line, glyph_len) in [("ab\u{26A0}\u{FE0F}cd", 6), ("ab\u{1F600}cd", 4)] {
            let after = 2 + glyph_len; // the byte of `c`

            // `ab` then a two-cell glyph, so `c` is at column 4.
            assert_eq!(display_col_of(line, after), 4, "{line:?}");
            assert_eq!(display_col_of(line, after + 1), 5, "{line:?}");
            // The whole line is six columns wide.
            assert_eq!(display_col_of(line, line.len()), 6, "{line:?}");

            // Both of the glyph's cells name the glyph; the next one is `c`.
            assert_eq!(byte_at_display_col(line, 2), 2, "{line:?}");
            assert_eq!(byte_at_display_col(line, 3), 2, "{line:?}");
            assert_eq!(byte_at_display_col(line, 4), after, "{line:?}");
            assert_eq!(byte_at_display_col(line, 9), line.len(), "{line:?}");
        }
    }
}
