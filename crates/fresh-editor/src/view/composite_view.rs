//! View state for composite buffers
//!
//! Manages viewport, cursor, and focus state for composite buffer rendering.

use crate::model::buffer::TextBuffer;
use crate::model::composite_buffer::{CompositeBuffer, CompositeLayout};
use crate::model::cursor::Cursors;
use crate::model::event::BufferId;
use crate::primitives::display_width::char_width;
use crate::view::ui::view_pipeline::{should_show_line_number, ViewLine, ViewLineIterator};
use std::collections::HashMap;
use std::ops::Range;

/// The line-number gutter each composite pane draws before its text.
pub const PANE_GUTTER_WIDTH: u16 = 4;

/// Where each pane of a composite view sits across the width it is drawn in.
///
/// **A function of the composite and the width, not a record of the last
/// paint.** The painter used to compute the widths and store them on the
/// view state (`pane_widths`) for the event-time readers, which then
/// walked them with their own idea of the separator: a click added one
/// column per pane whether or not the layout drew a separator, so in a
/// layout without one every pane after the first was hit one column off.
/// Now the painter and each reader build the same value from the same two
/// inputs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PaneLayout {
    /// Each pane's width, gutter included.
    pub widths: Vec<u16>,
    /// The columns drawn between two panes: one for a side-by-side layout
    /// that shows a separator, none otherwise.
    pub separator_width: u16,
}

impl PaneLayout {
    pub fn new(composite: &CompositeBuffer, width: u16) -> Self {
        let pane_count = composite.sources.len();
        if pane_count == 0 {
            return Self {
                widths: Vec::new(),
                separator_width: 0,
            };
        }
        let separator_width = match &composite.layout {
            CompositeLayout::SideBySide { show_separator, .. } => u16::from(*show_separator),
            _ => 0,
        };
        let available = width.saturating_sub((pane_count as u16 - 1) * separator_width);
        let widths = match &composite.layout {
            CompositeLayout::SideBySide { ratios, .. } => {
                let default_ratio = 1.0 / pane_count as f32;
                ratios
                    .iter()
                    .chain(std::iter::repeat(&default_ratio))
                    .take(pane_count)
                    .map(|r| (available as f32 * r).round() as u16)
                    .collect()
            }
            _ => vec![available / pane_count as u16; pane_count],
        };
        Self {
            widths,
            separator_width,
        }
    }

    pub fn pane_count(&self) -> usize {
        self.widths.len()
    }

    /// The column pane `index` starts at, from the left of the view.
    pub fn pane_x(&self, index: usize) -> u16 {
        self.widths
            .iter()
            .take(index)
            .map(|w| w + self.separator_width)
            .sum()
    }

    /// The pane under column `x` (from the left of the view). A separator
    /// belongs to the pane on its left, and a column past the last pane to
    /// the last pane.
    pub fn pane_at(&self, x: u16) -> usize {
        let mut right = 0u16;
        for (i, w) in self.widths.iter().enumerate() {
            right += w + self.separator_width;
            if x < right {
                return i;
            }
        }
        self.pane_count().saturating_sub(1)
    }

    /// Where pane `index` is drawn when the panes run right to left (an RTL
    /// UI): the first pane on the right.
    pub fn visual_pane_x(&self, index: usize) -> u16 {
        self.widths
            .iter()
            .skip(index + 1)
            .map(|w| w + self.separator_width)
            .sum()
    }

    /// The columns the panes and separators cover.
    fn used_width(&self) -> u16 {
        let n = self.pane_count() as u16;
        self.widths.iter().sum::<u16>() + n.saturating_sub(1) * self.separator_width
    }

    /// Column `x` of the left-to-right layout, as drawn when the panes run
    /// right to left. A pane keeps its own columns in order (its text is
    /// reordered on its own); a separator stays between the same two panes.
    pub fn rtl_visual_x(&self, x: u16) -> u16 {
        if x >= self.used_width() {
            return x;
        }
        for i in 0..self.pane_count() {
            let start = self.pane_x(i);
            let w = self.widths[i];
            if x < start + w {
                return self.visual_pane_x(i) + (x - start);
            }
            if x < start + w + self.separator_width {
                // Between pane i and i + 1: right of pane i + 1.
                return self.visual_pane_x(i + 1) + self.widths[i + 1] + (x - start - w);
            }
        }
        x
    }

    /// The inverse of [`Self::rtl_visual_x`]: a column as drawn right to
    /// left → the left-to-right layout's column.
    pub fn rtl_logical_x(&self, x: u16) -> u16 {
        (0..self.used_width())
            .find(|&l| self.rtl_visual_x(l) == x)
            .unwrap_or(x)
    }

    /// How many columns of text pane `index` shows beside its gutter.
    pub fn text_width(&self, index: usize) -> usize {
        usize::from(
            self.widths
                .get(index)
                .copied()
                .unwrap_or(0)
                .saturating_sub(PANE_GUTTER_WIDTH),
        )
    }
}

/// View state for a composite buffer in a split
#[derive(Debug, Clone)]
pub struct CompositeViewState {
    /// The composite buffer being displayed
    pub composite_id: BufferId,

    /// Independent viewport per pane
    pub pane_viewports: Vec<PaneViewport>,

    /// Which pane has focus (0-indexed)
    pub focused_pane: usize,

    /// Single scroll position (display row)
    /// All panes scroll together via alignment
    pub scroll_row: usize,

    /// Current cursor row (for navigation highlighting)
    pub cursor_row: usize,

    /// Current cursor column within the focused pane
    pub cursor_column: usize,

    /// Desired column for vertical navigation (sticky column)
    /// When moving up/down, the cursor tries to return to this column
    pub sticky_column: usize,

    /// Cursor positions per pane (for editing)
    pub pane_cursors: Vec<Cursors>,

    /// Whether visual selection mode is active
    pub visual_mode: bool,

    /// Selection anchor row (where selection started)
    pub selection_anchor_row: usize,

    /// Selection anchor column (where selection started)
    pub selection_anchor_column: usize,
}

impl CompositeViewState {
    /// Create a new composite view state for the given buffer
    pub fn new(composite_id: BufferId, pane_count: usize) -> Self {
        Self {
            composite_id,
            pane_viewports: (0..pane_count).map(|_| PaneViewport::default()).collect(),
            focused_pane: 0,
            scroll_row: 0,
            cursor_row: 0,
            cursor_column: 0,
            sticky_column: 0,
            pane_cursors: (0..pane_count).map(|_| Cursors::new()).collect(),
            visual_mode: false,
            selection_anchor_row: 0,
            selection_anchor_column: 0,
        }
    }

    /// Start visual selection at current cursor position
    pub fn start_visual_selection(&mut self) {
        self.visual_mode = true;
        self.selection_anchor_row = self.cursor_row;
        self.selection_anchor_column = self.cursor_column;
    }

    /// Clear visual selection
    pub fn clear_selection(&mut self) {
        self.visual_mode = false;
    }

    /// Get selection row range (start_row, end_row) inclusive
    /// Returns None if not in visual mode
    pub fn selection_row_range(&self) -> Option<(usize, usize)> {
        if !self.visual_mode {
            return None;
        }
        let start = self.selection_anchor_row.min(self.cursor_row);
        let end = self.selection_anchor_row.max(self.cursor_row);
        Some((start, end))
    }

    /// Get the column range that is selected for a given row
    /// Returns (start_col, end_col) where end_col is exclusive
    /// Returns None if row is not in selection
    pub fn selection_column_range(&self, row: usize) -> Option<(usize, usize)> {
        if !self.visual_mode {
            return None;
        }

        let (start_row, end_row) = self.selection_row_range()?;
        if row < start_row || row > end_row {
            return None;
        }

        // Determine which position is "start" and which is "end"
        let (sel_start_row, sel_start_col, sel_end_row, sel_end_col) = if self.selection_anchor_row
            < self.cursor_row
            || (self.selection_anchor_row == self.cursor_row
                && self.selection_anchor_column <= self.cursor_column)
        {
            (
                self.selection_anchor_row,
                self.selection_anchor_column,
                self.cursor_row,
                self.cursor_column,
            )
        } else {
            (
                self.cursor_row,
                self.cursor_column,
                self.selection_anchor_row,
                self.selection_anchor_column,
            )
        };

        // For multi-row selection:
        // - First row: from start_col to end of line (usize::MAX)
        // - Middle rows: entire line (0 to usize::MAX)
        // - Last row: from 0 to end_col
        // For single-row selection: from start_col to end_col
        if sel_start_row == sel_end_row {
            // Single row selection
            Some((sel_start_col, sel_end_col))
        } else if row == sel_start_row {
            // First row of multi-row selection
            Some((sel_start_col, usize::MAX))
        } else if row == sel_end_row {
            // Last row of multi-row selection
            Some((0, sel_end_col))
        } else {
            // Middle row - entire line selected
            Some((0, usize::MAX))
        }
    }

    /// Move cursor down, auto-scrolling if needed.
    /// Keeps cursor at least SCROLL_MARGIN lines from the bottom edge of the viewport.
    pub fn move_cursor_down(&mut self, max_row: usize, viewport_height: usize) {
        const SCROLL_MARGIN: usize = 3;
        if self.cursor_row < max_row {
            self.cursor_row += 1;
            let margin = SCROLL_MARGIN.min(viewport_height.saturating_sub(1) / 2);
            if self.cursor_row + margin >= self.scroll_row + viewport_height {
                self.scroll_row += 1;
            }
        }
    }

    /// Move cursor up, auto-scrolling if needed.
    /// Keeps cursor at least SCROLL_MARGIN lines from the top edge of the viewport.
    pub fn move_cursor_up(&mut self, viewport_height: usize) {
        const SCROLL_MARGIN: usize = 3;
        if self.cursor_row > 0 {
            self.cursor_row -= 1;
            let margin = SCROLL_MARGIN.min(viewport_height.saturating_sub(1) / 2);
            if self.cursor_row < self.scroll_row + margin && self.scroll_row > 0 {
                self.scroll_row -= 1;
            }
        }
    }

    /// Move cursor to top
    pub fn move_cursor_to_top(&mut self) {
        self.cursor_row = 0;
        self.scroll_row = 0;
    }

    /// Move cursor to bottom
    pub fn move_cursor_to_bottom(&mut self, max_row: usize, viewport_height: usize) {
        self.cursor_row = max_row;
        self.scroll_row = max_row.saturating_sub(viewport_height.saturating_sub(1));
    }

    /// Move cursor left by one column
    pub fn move_cursor_left(&mut self, columns: &[usize]) {
        if let Some(&col) = columns.iter().rev().find(|&&c| c < self.cursor_column) {
            self.cursor_column = col;
            self.sticky_column = col;
            // A step left can only leave the view on its left, which needs
            // no width to correct.
            self.reveal_cursor_column(0);
        }
    }

    /// Move the cursor right, to the next cell a cluster starts at.
    pub fn move_cursor_right(&mut self, columns: &[usize], text_width: usize) {
        if let Some(&col) = columns.iter().find(|&&c| c > self.cursor_column) {
            self.cursor_column = col;
            self.sticky_column = col;
            self.reveal_cursor_column(text_width);
        }
    }

    /// Move cursor to start of line
    pub fn move_cursor_to_line_start(&mut self) {
        self.cursor_column = 0;
        self.sticky_column = 0;
        // Reset horizontal scroll for all panes
        for viewport in &mut self.pane_viewports {
            viewport.left_column = 0;
        }
    }

    /// Move cursor to end of line
    pub fn move_cursor_to_line_end(&mut self, line_length: usize, text_width: usize) {
        self.cursor_column = line_length;
        self.sticky_column = line_length;
        self.reveal_cursor_column(text_width);
    }

    /// Scroll every pane sideways, together, so the cursor's column is among
    /// the `text_width` columns each shows: to the cursor when it is left of
    /// the view, and so it sits at the right edge when it is past it.
    pub fn reveal_cursor_column(&mut self, text_width: usize) {
        let left = self
            .pane_viewports
            .get(self.focused_pane)
            .map_or(0, |v| v.left_column);
        let new_left = if self.cursor_column < left {
            self.cursor_column
        } else if text_width > 0 && self.cursor_column >= left + text_width {
            self.cursor_column + 1 - text_width
        } else {
            return;
        };
        for viewport in &mut self.pane_viewports {
            viewport.left_column = new_left;
        }
    }

    /// Clamp cursor column to line length, using sticky column if possible
    /// Call this after vertical movement to adjust cursor to new line's length
    pub fn clamp_cursor_to_line(&mut self, columns: &[usize]) {
        // The sticky column, back to the cell the cluster covering it starts
        // at: a caret resting mid-glyph is a caret the renderer cannot paint,
        // because it paints one cell per cluster (issue #3956).
        self.cursor_column = columns
            .iter()
            .rev()
            .find(|&&c| c <= self.sticky_column)
            .copied()
            .unwrap_or(0);
    }

    /// Scroll all panes together by delta lines
    pub fn scroll(&mut self, delta: isize, max_row: usize) {
        if delta >= 0 {
            self.scroll_row = self.scroll_row.saturating_add(delta as usize).min(max_row);
        } else {
            self.scroll_row = self.scroll_row.saturating_sub(delta.unsigned_abs());
        }
    }

    /// Set scroll to a specific row
    pub fn set_scroll_row(&mut self, row: usize, max_row: usize) {
        self.scroll_row = row.min(max_row);
    }

    /// Scroll to bottom
    pub fn scroll_to_bottom(&mut self, total_rows: usize, viewport_height: usize) {
        self.scroll_row = total_rows.saturating_sub(viewport_height);
    }

    /// Page down
    pub fn page_down(&mut self, viewport_height: usize, max_row: usize) {
        self.scroll_row = self.scroll_row.saturating_add(viewport_height).min(max_row);
    }

    /// Page up
    pub fn page_up(&mut self, viewport_height: usize) {
        self.scroll_row = self.scroll_row.saturating_sub(viewport_height);
    }

    /// Switch focus to the next pane
    pub fn focus_next_pane(&mut self) {
        if !self.pane_viewports.is_empty() {
            self.focused_pane = (self.focused_pane + 1) % self.pane_viewports.len();
        }
    }

    /// Switch focus to the previous pane
    pub fn focus_prev_pane(&mut self) {
        let count = self.pane_viewports.len();
        if count > 0 {
            self.focused_pane = (self.focused_pane + count - 1) % count;
        }
    }

    /// Get the viewport for a specific pane
    pub fn get_pane_viewport(&self, pane_index: usize) -> Option<&PaneViewport> {
        self.pane_viewports.get(pane_index)
    }
}

/// Viewport state for a single pane within a composite
#[derive(Debug, Clone, Default)]
pub struct PaneViewport {
    /// Horizontal scroll offset for this pane
    pub left_column: usize,
}

/// One cell of a pane's row as a composite draws it: a character of the
/// line as laid out ([`ViewLine::text`]: tabs expanded), the columns it
/// takes, the source byte it came from, and whether it is a changed
/// character, selected, or under the cursor.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PaneCell {
    pub ch: char,
    pub width: usize,
    pub source_byte: Option<usize>,
    pub changed: bool,
    pub selected: bool,
    pub cursor: bool,
}

/// A pane's row of text as a composite draws it, from its first column
/// shown: the cells, the columns they take, and where the cursor is drawn
/// in the blank after them (columns past the last cell), if there.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PaneRow {
    pub cells: Vec<PaneCell>,
    pub rendered: usize,
    pub padding_cursor: Option<usize>,
}

/// Line `view_line` of a pane laid out in `max_width` columns from column
/// `left_column`: each character a cell of its display width, marked
/// changed where its index is in `inline_ranges`, selected where its
/// column is in `selection_cols`, and the cursor's cell where its column
/// is `cursor_column` (`show_cursor`: the row holds the cursor). The
/// editor's renderer styles these cells, and the workspace server sends
/// them to a client that draws composites itself.
pub fn pane_row(
    view_line: &ViewLine,
    left_column: usize,
    max_width: usize,
    show_cursor: bool,
    cursor_column: usize,
    inline_ranges: &[Range<usize>],
    selection_cols: Option<(usize, usize)>,
) -> PaneRow {
    let mut row = PaneRow::default();
    let mut col = 0usize;
    // **A cell's width is the distance to the next one's column**, as the
    // view pipeline recorded them: it advances once per grapheme cluster, by
    // the cluster's width, so the whole width lands on a cluster's first
    // codepoint and 0 on the rest. Summing `char_width` per codepoint instead
    // measured a base plus `U+FE0F` at one column where the renderer paints
    // two, so every cell after one was a column left of where the pane's own
    // renderer put it, and the cursor and selection marks landed on the wrong
    // character — the composite and remote path's share of issue #3956.
    // `cells.rs` reads the same columns for the same reason (#1577).
    let total = view_line.visual_width();
    let width_of = |char_idx: usize, ch: char| -> usize {
        match view_line.char_visual_cols.get(char_idx) {
            Some(&here) => view_line
                .char_visual_cols
                .get(char_idx + 1)
                .copied()
                .unwrap_or(total)
                .saturating_sub(here),
            // A `ViewLine` built without the per-character columns (a
            // synthesized row) has only the codepoint to go on.
            None => char_width(ch),
        }
    };
    for (char_idx, ch) in view_line.text.chars().enumerate() {
        // The pipeline gives a row's own line ending a column, because it is
        // where a caret at the end of the line goes; it draws nothing, so a
        // pane row does not count it, as the terminal renderer's cell pass
        // does not either.
        let cw = match ch {
            '\n' | '\r' => 0,
            _ => width_of(char_idx, ch),
        };
        // Skip characters before left_column
        if col < left_column {
            col += cw;
            continue;
        }
        if row.rendered >= max_width {
            break;
        }
        // **A cell with no width of its own carries no mark.** The marks say
        // which cell is under the cursor or in the selection, and a cluster's
        // continuation codepoint shares its base's cell: the pipeline records
        // it at the column *past* the cluster, so testing that column marked
        // the glyph as well as the character after it.
        let marked = cw > 0;
        row.cells.push(PaneCell {
            ch,
            width: cw,
            source_byte: view_line.char_source_bytes.get(char_idx).and_then(|b| *b),
            changed: inline_ranges.iter().any(|r| r.contains(&char_idx)),
            selected: marked
                && selection_cols
                    .map(|(start, end)| col >= start && col < end)
                    .unwrap_or(false),
            cursor: marked && show_cursor && col == cursor_column,
        });
        col += cw;
        row.rendered += cw;
    }
    if row.rendered < max_width {
        let cursor_visual = cursor_column.saturating_sub(left_column);
        if show_cursor && cursor_visual >= row.rendered && cursor_visual < max_width {
            row.padding_cursor = Some(cursor_visual - row.rendered);
        }
    }
    row
}

/// Each source line's index in `lines`, a pane's [`ViewLine`]s laid out
/// from the start of line `first_line`: a row that shows a line number
/// starts the next line.
pub fn view_line_index(lines: &[ViewLine], first_line: usize) -> HashMap<usize, usize> {
    let mut index = HashMap::new();
    let mut current_line = first_line;
    for (idx, view_line) in lines.iter().enumerate() {
        if should_show_line_number(view_line) {
            index.insert(current_line, idx);
            current_line += 1;
        }
    }
    index
}

/// Lines `first_line..=last_line` of `buffer` laid out as a composite pane
/// lays out its source's lines (wrapping off, tabs `tab_size` wide), by
/// the editor's view pipeline: its base tokens and [`ViewLineIterator`].
/// For a source with no decorations of its own (a workspace server's
/// composite, whose sources are texts and documents) this is what the
/// editor's renderer builds. With each line's index.
pub fn source_view_lines(
    buffer: &mut TextBuffer,
    first_line: usize,
    last_line: usize,
    tab_size: usize,
) -> (Vec<ViewLine>, HashMap<usize, usize>) {
    let top_byte = buffer.line_start_offset(first_line).unwrap_or(0);
    let is_binary = buffer.is_binary();
    let line_ending = buffer.line_ending();
    let tokens = crate::view::ui::split_rendering::SplitRenderer::build_base_tokens_for_hook(
        buffer,
        top_byte,
        80,
        last_line - first_line + 10,
        is_binary,
        line_ending,
    );
    let at_buffer_end = tokens
        .iter()
        .filter_map(|t| t.source_offset)
        .max()
        .unwrap_or(0)
        + 2
        >= buffer.len();
    let lines: Vec<ViewLine> =
        ViewLineIterator::new(&tokens, is_binary, !is_binary, tab_size, at_buffer_end).collect();
    let index = view_line_index(&lines, first_line);
    (lines, index)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_composite_view_scroll() {
        let mut view = CompositeViewState::new(BufferId(1), 2);
        assert_eq!(view.scroll_row, 0);

        view.scroll(10, 100);
        assert_eq!(view.scroll_row, 10);

        view.scroll(-5, 100);
        assert_eq!(view.scroll_row, 5);

        view.scroll(-10, 100);
        assert_eq!(view.scroll_row, 0); // Doesn't go negative
    }

    #[test]
    fn test_composite_view_focus() {
        let mut view = CompositeViewState::new(BufferId(1), 3);
        assert_eq!(view.focused_pane, 0);

        view.focus_next_pane();
        assert_eq!(view.focused_pane, 1);

        view.focus_next_pane();
        assert_eq!(view.focused_pane, 2);

        view.focus_next_pane();
        assert_eq!(view.focused_pane, 0); // Wraps around

        view.focus_prev_pane();
        assert_eq!(view.focused_pane, 2);
    }

    fn side_by_side(show_separator: bool) -> CompositeBuffer {
        use crate::model::composite_buffer::SourcePane;
        let pane = |label: &str| SourcePane::new(BufferId(1), label, false);
        CompositeBuffer::new(
            BufferId(9),
            "diff".into(),
            "diff-view".into(),
            CompositeLayout::SideBySide {
                ratios: vec![0.5, 0.5],
                show_separator,
            },
            vec![pane("OLD"), pane("NEW")],
        )
    }

    #[test]
    fn a_separator_takes_a_column_between_panes() {
        let layout = PaneLayout::new(&side_by_side(true), 81);
        assert_eq!(layout.widths, vec![40, 40]);
        assert_eq!(layout.pane_x(1), 41);
        assert_eq!(layout.pane_at(39), 0);
        assert_eq!(layout.pane_at(40), 0, "the separator is the left pane's");
        assert_eq!(layout.pane_at(41), 1);
    }

    /// One `ViewLine` for `text`, laid out as the view pipeline lays a
    /// pane's line out.
    fn view_line_of(text: &str) -> ViewLine {
        use fresh_core::api::{ViewTokenWire, ViewTokenWireKind};
        let tokens = vec![ViewTokenWire {
            source_offset: Some(0),
            kind: ViewTokenWireKind::Text(text.to_string()),
            style: None,
        }];
        ViewLineIterator::new(&tokens, false, true, 4, true)
            .next()
            .expect("one line")
    }

    /// The column each cell of a pane row sits at, and what is drawn there.
    fn columns(row: &PaneRow) -> Vec<(usize, char)> {
        let mut out = Vec::new();
        let mut col = 0;
        for cell in &row.cells {
            if cell.width > 0 {
                out.push((col, cell.ch));
            }
            col += cell.width;
        }
        out
    }

    /// A composite pane lays its cells out in the columns the renderer
    /// paints them in, so a base character followed by `U+FE0F` takes the two
    /// columns it is drawn in. Measuring per codepoint gave it one, which put
    /// every cell after it a column left and marked the cursor and the
    /// selection on the wrong character (issue #3956). The natively-wide
    /// `U+1F600` is the control.
    #[test]
    fn a_pane_row_lays_an_emoji_presentation_sequence_out_in_two_columns() {
        for (text, glyph) in [
            ("ab\u{26A0}\u{FE0F}cd", '\u{26A0}'),
            ("ab\u{1F600}cd", '\u{1F600}'),
        ] {
            let line = view_line_of(text);
            // Cursor on content column 4, which is the `c`.
            let row = pane_row(&line, 0, 20, true, 4, &[], Some((4, 5)));

            assert_eq!(
                columns(&row),
                vec![(0, 'a'), (1, 'b'), (2, glyph), (4, 'c'), (5, 'd')],
                "{text:?}"
            );
            let marked: Vec<char> = row
                .cells
                .iter()
                .filter(|c| c.cursor)
                .map(|c| c.ch)
                .collect();
            assert_eq!(marked, vec!['c'], "{text:?}: the cursor's own cell");
            let selected: Vec<char> = row
                .cells
                .iter()
                .filter(|c| c.selected)
                .map(|c| c.ch)
                .collect();
            assert_eq!(selected, vec!['c'], "{text:?}: the selected cell");
            assert_eq!(row.rendered, line.visual_width(), "{text:?}");
        }
    }

    #[test]
    fn without_a_separator_the_second_pane_starts_where_the_first_ends() {
        let layout = PaneLayout::new(&side_by_side(false), 80);
        assert_eq!(layout.widths, vec![40, 40]);
        assert_eq!(layout.pane_x(1), 40);
        assert_eq!(layout.pane_at(39), 0);
        assert_eq!(layout.pane_at(40), 1);
        assert_eq!(layout.text_width(1), 36);
    }
}
