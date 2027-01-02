use super::theme::CellThemeInfo;
use crate::model::cursor::GoalColumn;
use crate::model::event::BufferId;
use std::collections::HashSet;

/// Mapping from visual row to buffer positions for mouse click handling
/// Each entry represents one visual row with byte position info for click handling
#[derive(Debug, Clone, Default)]
pub struct ViewLineMapping {
    /// Source byte offset for each character (None for injected/virtual content)
    pub char_source_bytes: Vec<Option<usize>>,
    /// Character index at each visual column (for O(1) mouse clicks)
    pub visual_to_char: Vec<usize>,
    /// Last valid byte position in this visual row (newline for real lines, last char for wrapped)
    /// Clicks past end of visible text position cursor here
    pub line_end_byte: usize,
    /// True iff this visual row was rendered for a plugin-injected
    /// virtual line (live-diff deletion overlays, markdown_compose
    /// borders, …) rather than for actual buffer content. Used by
    /// `move_visual_line` to skip past these rows without stranding
    /// the cursor on a position whose `line_end_byte` was inherited
    /// from the previous source row.
    pub is_plugin_virtual: bool,
    /// The virtual line this row draws, when it draws one.
    pub virtual_text: Option<crate::view::virtual_text::VirtualTextId>,
    /// One byte past the last character this row drew, when the row ends on a
    /// content character rather than on a separator. `None` when
    /// `line_end_byte` is already the row's end position — a row ending at its
    /// line ending, or at the whitespace a wrap consumed.
    ///
    /// A compose-mode soft break consumes the space it broke on, so the rows it
    /// wraps end on a content character and the position past it is carried by
    /// no cell. It still belongs to this row: it is where `End` goes and where
    /// the caret is drawn (`row_end_exclusive` in `render_line`). Without it
    /// the row below claims the byte, and a `Home` or `Up` after `End` acts on
    /// the wrong row.
    pub end_exclusive: Option<usize>,
    /// The same position — one byte past the last character this row drew —
    /// when a cell *does* carry it: a soft wrap that broke the row inside a run
    /// with no whitespace in it (CJK text, a long URL, a token longer than the
    /// row) leaves the byte past the row's last character as the first
    /// character of the row BELOW, which draws it.
    ///
    /// Two rows can then each claim the byte with reason, and which of them
    /// shows the caret is the cursor's own goal column — the column it walked
    /// to and is still aiming for (`Cursor::sticky_column`). At or past this
    /// row's content end the caret belongs here, past the row's last
    /// character, which is where `End` and a click past the row leave it; below
    /// that (a `Home`, a click, a `Left` onto the row below) the row below
    /// draws it as its first character. `None` for every other row.
    pub contested_end: Option<usize>,
}

impl ViewLineMapping {
    /// Get source byte at a given visual column (O(1) for mouse clicks)
    #[inline]
    pub fn source_byte_at_visual_col(&self, visual_col: usize) -> Option<usize> {
        let char_idx = self.visual_to_char.get(visual_col).copied()?;
        self.char_source_bytes.get(char_idx).copied().flatten()
    }

    /// Find the nearest source byte to a given visual column, searching outward.
    /// Returns the source byte at the closest valid visual column.
    pub fn nearest_source_byte(&self, goal_col: usize) -> Option<usize> {
        let width = self.visual_to_char.len();
        if width == 0 {
            return None;
        }
        // Search outward from goal_col: try +1, -1, +2, -2, ...
        for delta in 1..width {
            if goal_col + delta < width {
                if let Some(byte) = self.source_byte_at_visual_col(goal_col + delta) {
                    return Some(byte);
                }
            }
            if delta <= goal_col {
                if let Some(byte) = self.source_byte_at_visual_col(goal_col - delta) {
                    return Some(byte);
                }
            }
        }
        None
    }

    /// Check if this visual row contains the given byte position
    #[inline]
    pub fn contains_byte(&self, byte_pos: usize) -> bool {
        // A row contains a byte if it's in the char_source_bytes range
        // The first valid source byte marks the start, line_end_byte marks the end
        // The smallest byte rather than the first cell's: a row of bidi
        // text is in visual order, so its first cell need not be its start.
        if let Some(first_byte) = self.char_source_bytes.iter().filter_map(|b| *b).min() {
            byte_pos >= first_byte && byte_pos <= self.line_end_byte
        } else if self.is_plugin_virtual {
            // A plugin-injected row owns no byte of its own: its
            // `line_end_byte` was inherited from the row above (0 when it is
            // the first row on screen). Claiming that byte hides the real row
            // that owns it from `find_visual_row`, which returns the *first*
            // match — and every caller of that lookup is asking "which row is
            // the cursor drawn on", never "which row was injected here".
            //
            // A git-blame header above the buffer's first line is the case
            // where the two answers differ: it inherits `line_end_byte == 0`,
            // so a cursor at byte 0 resolved to the header row, and MoveDown
            // stepped from it onto line 1 — byte 0 again. Down did nothing
            // until the cursor was moved off the start of the buffer some
            // other way.
            false
        } else {
            // Empty row with no injected content (trailing line past the final
            // newline, blank source line) - only matches at line_end_byte.
            byte_pos == self.line_end_byte
        }
    }

    /// Get the first source byte position in this row (if any)
    #[inline]
    pub fn first_source_byte(&self) -> Option<usize> {
        // Smallest, not leftmost: see `contains_byte`.
        self.char_source_bytes.iter().filter_map(|b| *b).min()
    }

    /// The position just past everything this row drew: `line_end_byte`,
    /// except on a row that ends on a content character, where the row's end
    /// is the position past that character (`end_exclusive` when no cell
    /// carries it, `contested_end` when the row below draws it).
    #[inline]
    pub fn row_end(&self) -> usize {
        self.end_exclusive
            .or(self.contested_end)
            .unwrap_or(self.line_end_byte)
    }

    /// Visual column just past the last *content* cell: the last
    /// source-backed cell whose byte is before the row's end. The
    /// newline cell (a line-ending indicator or cursor indicator) and
    /// trailing decoration-only cells don't count, so an empty line is 0
    /// whether or not it drew a cell for its newline, and a one-character
    /// line is 1.
    ///
    /// Measured against [`Self::row_end`], not `line_end_byte`: a row that
    /// ends on a content character reports that character's own byte as
    /// `line_end_byte`, so counting cells before it left out the row's last
    /// character and read one character short — which is what made a click on
    /// that character resolve as a click past the row's content.
    pub fn content_end_col(&self) -> usize {
        let row_end = self.row_end();
        self.visual_to_char
            .iter()
            .enumerate()
            .rev()
            .find(|(_, &char_idx)| {
                self.char_source_bytes
                    .get(char_idx)
                    .is_some_and(|b| b.is_some_and(|b| b < row_end))
            })
            .map(|(visual_col, _)| visual_col + 1)
            .unwrap_or(0)
    }

    /// Whether this row claims the caret for a cursor at `byte_pos` whose
    /// goal column is `goal_col`: the byte is the row's contested end — the
    /// row below draws it as its first character — and the cursor is still
    /// aiming at or past this row's content end, which is where `End` and a
    /// click past the row's content leave it.
    pub fn claims_contested_end(&self, byte_pos: usize, goal_col: Option<GoalColumn>) -> bool {
        self.contested_end == Some(byte_pos)
            // `GoalColumn::is_past_content_end` keeps the rule, column-0
            // floor and all, in one place: the question is asked from the
            // caret gate and the click path too.
            && goal_col.is_some_and(|col| col.is_past_content_end(self.content_end_col()))
    }
}

#[cfg(test)]
mod view_line_mapping_tests {
    use super::{GoalColumn, ViewLineMapping};

    fn mapping(cells: &[Option<usize>], line_end_byte: usize) -> ViewLineMapping {
        ViewLineMapping {
            char_source_bytes: cells.to_vec(),
            visual_to_char: (0..cells.len()).collect(),
            line_end_byte,
            is_plugin_virtual: false,
            virtual_text: None,
            end_exclusive: None,
            contested_end: None,
        }
    }

    /// A goal column, as the cases below spell it: a plain column.
    fn goal(col: usize) -> Option<GoalColumn> {
        Some(GoalColumn::walked(col))
    }

    /// A row a soft wrap broke inside a run: `line_end_byte` is its last
    /// character's own byte and `contested_end` the position past it, which
    /// the row below draws.
    fn wrapped_in_run(cells: &[Option<usize>], line_end_byte: usize) -> ViewLineMapping {
        ViewLineMapping {
            contested_end: Some(line_end_byte + 1),
            ..mapping(cells, line_end_byte)
        }
    }

    /// Issue #3351: a one-character line has one cell and must not read as
    /// empty; an empty line is empty whether or not its newline drew a cell.
    #[test]
    fn content_end_col_counts_content_cells_only() {
        // "}\n" at byte 10: one cell for `}`, the newline draws none.
        assert_eq!(mapping(&[Some(10)], 11).content_end_col(), 1);
        // Empty line at byte 10, newline drawn as an indicator cell.
        assert_eq!(mapping(&[Some(10)], 10).content_end_col(), 0);
        // Empty line, newline draws no cell.
        assert_eq!(mapping(&[], 10).content_end_col(), 0);
        // "ab" followed by decoration cells with no source byte.
        assert_eq!(
            mapping(&[Some(0), Some(1), None, None], 2).content_end_col(),
            2
        );
    }

    /// A row that ends on a content character — one a wrap broke, the break
    /// having consumed the separator it fell on — reports that character's
    /// own byte as `line_end_byte`, and the position past it as the row's
    /// end. Measured against `line_end_byte` the row read one character
    /// short, so a click on its last character read as a click past the row.
    #[test]
    fn content_end_col_counts_the_last_character_of_a_row_a_wrap_broke() {
        // "ab" wrapped after `b`, the space past it consumed by the break.
        let row = ViewLineMapping {
            end_exclusive: Some(2),
            ..mapping(&[Some(0), Some(1)], 1)
        };
        assert_eq!(row.content_end_col(), 2);
        assert_eq!(row.row_end(), 2);
        // The cell is still there and still maps to `b`.
        assert_eq!(row.source_byte_at_visual_col(1), Some(1));
    }

    /// The same, where the byte past the row's last character is the first
    /// character of the row below rather than a consumed separator.
    #[test]
    fn content_end_col_counts_the_last_character_of_a_row_wrapped_in_a_run() {
        // "ab|cd" wrapped after `b`: cells for `a` and `b`, the row's end is
        // `c`'s byte, which the row below draws.
        let row = wrapped_in_run(&[Some(0), Some(1)], 1);
        assert_eq!(row.content_end_col(), 2);
        assert_eq!(row.row_end(), 2);
        assert_eq!(row.source_byte_at_visual_col(1), Some(1));
    }

    /// The contested byte goes to the row above only for a cursor still
    /// aiming at or past that row's end — where `End` and a click past the
    /// row's content leave it, and not where `Home` or a click on the row
    /// below does.
    #[test]
    fn a_contested_end_is_claimed_by_the_goal_column() {
        let row = wrapped_in_run(&[Some(0), Some(1)], 1);
        assert!(row.claims_contested_end(2, goal(2)));
        assert!(row.claims_contested_end(2, goal(9)));
        assert!(!row.claims_contested_end(2, goal(1)));
        assert!(!row.claims_contested_end(2, goal(0)));
        assert!(!row.claims_contested_end(2, None));
        // Another byte of the row is its own cell's, never contested.
        assert!(!row.claims_contested_end(1, goal(2)));
        // A row that ends at its line ending has nothing to claim.
        assert!(!mapping(&[Some(0), Some(1)], 2).claims_contested_end(2, goal(9)));
    }

    /// The trailing cells a whole-row background is painted into (an
    /// `extend_to_line_end` overlay, a diff row's wash) carry the row's end,
    /// so they fall outside the row's content: a click on one is a click past
    /// the row's text, which resolves to the row's end rather than back onto
    /// its last character.
    ///
    /// They used to carry `line_end_byte`, which on a soft-wrapped row is that
    /// last character's own byte and so compares as content — the row's content
    /// end then covered its whole rendered width (issue #4075).
    #[test]
    fn content_end_col_leaves_out_the_cells_a_row_background_fills() {
        // "ab|cd" wrapped after `b`, with two cells of fill past it carrying
        // the row's end (byte 2, `c`'s, which the row below draws).
        let row = wrapped_in_run(&[Some(0), Some(1), Some(2), Some(2)], 1);
        assert_eq!(row.row_end(), 2);
        assert_eq!(row.content_end_col(), 2);
        // The fill is still navigable: a click on it resolves to the row's end.
        assert_eq!(row.source_byte_at_visual_col(3), Some(2));
    }

    /// Column 0 is where `Home`, a `Left` step and a click on the row below
    /// leave the cursor, so it never claims the byte — not even on a row that
    /// measures its own content end as 0. `contested_end` is derived from the
    /// view line and `content_end_col` from the row's cells, so the two can
    /// disagree; without a floor the comparison `0 >= 0` held and the row
    /// above took a byte the cursor had walked onto from below.
    #[test]
    fn a_contested_end_is_never_claimed_by_column_zero() {
        // A row whose cells carry no source byte at all: content end 0.
        let no_content = ViewLineMapping {
            contested_end: Some(2),
            ..mapping(&[None, None], 1)
        };
        assert_eq!(no_content.content_end_col(), 0);
        assert!(!no_content.claims_contested_end(2, goal(0)));
        // A real column past the (empty) content still claims it.
        assert!(no_content.claims_contested_end(2, goal(1)));
    }
}

/// What the frame leaves behind for the next one: its size, the screen-indexed
/// cell-theme map, and the suggestion list's window. Per-window geometry is the
/// retained tree's: pane boxes on `Window::pane_rects`, tab rectangles by key
/// (`tabs::rects`), each pane's rows on its `PaneHandle`.
///
/// ## THE paint-recorded (`screen_space`-class) roster — EMPTY
///
/// This was the one enumeration of the parallel geometry path: chrome whose
/// rectangles were recorded at PAINT time rather than derived at event time,
/// because their geometry was a paint product. **No rectangle is recorded here
/// any longer.** `popup_areas` and `global_popup_areas` became keyed nodes
/// (`shell::popup::{rects_of, inner_rects_of}`) — both took the outer rect off
/// the tree and then re-derived the content rect by hand, so they were a second
/// statement of an answer the tree already held. `prompt_toolbar_boxes` was
/// listed here and existed nowhere in the workspace, a roster entry outliving
/// its field. And `suggestions_area` / `suggestions_outer_area` were a copy of
/// `shell::prompt::{suggestions_list_rect, suggestions_rect}` kept for one
/// reader, the web `Scene`, which asks the tree directly now.
///
/// `suggestions_window`, the last thing under that name, went when the
/// prompt's columns moved to the list's own cut. ADDING A SURFACE TO THE ROSTER
/// REQUIRES A RULING — event-time derivation is the default, and this class
/// must not grow back surface by surface (`docs/internal/retained-mode-ui.md`,
/// "The keyed geometry index"; the paint-time compositing arc is
/// sinelaw/fresh#3024).
#[derive(Debug, Clone, Default)]
pub(crate) struct ChromeLayout {
    /// Dimensions of the last rendered frame. See [`FrameDimensions`].
    pub last_frame: FrameDimensions,
    /// Per-cell theme key provenance recorded during rendering.
    /// Flat vec indexed as `row * width + col` where `width = last_frame.width`.
    pub cell_theme_map: Vec<CellThemeInfo>,
}

/// Width and height of the most recently rendered frame. Used to size the
/// cell-theme map and to clamp / replay layout against the latest frame
/// extent (macro replay, dock/overlay sizing). Grouped so the pair travels
/// together rather than as loose `last_frame_*` members of [`ChromeLayout`].
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct FrameDimensions {
    pub width: u16,
    pub height: u16,
}

impl ChromeLayout {
    /// Reset the cell theme map for a new frame
    pub fn reset_cell_theme_map(&mut self) {
        let total = self.last_frame.width as usize * self.last_frame.height as usize;
        self.cell_theme_map.clear();
        self.cell_theme_map.resize(total, CellThemeInfo::default());
    }

    /// Look up the theme info for a screen position
    pub fn cell_theme_at(&self, col: u16, row: u16) -> Option<&CellThemeInfo> {
        // **`col` is bounded against the width, not just the map's
        // length.** The index below is `row * width + col`, so a column
        // past the right edge lands on the *next row's* cells and answers
        // confidently about a cell the caller never asked about.
        if col >= self.last_frame.width {
            return None;
        }
        let idx = row as usize * self.last_frame.width as usize + col as usize;
        self.cell_theme_map.get(idx)
    }

    /// Write theme-key runs a chrome renderer captured during paint into the
    /// per-cell map. The runs carry screen coordinates; cells outside the
    /// frame are skipped.
    pub fn apply_theme_runs(&mut self, runs: &[super::theme::ThemeRun]) {
        let width = self.last_frame.width;
        super::theme::apply_theme_runs(&mut self.cell_theme_map, width, runs);
    }
}

/// Self-contained state for the Live Grep floating overlay's preview
/// pane (issue #1796).
///
/// Owned directly by `Editor::overlay_preview_state` rather than
/// living in `Editor::split_view_states` keyed by a synthetic
/// `LeafId`. This isolation matters because ~20 sites across the
/// editor iterate `split_view_states` for cross-cutting work
/// (workspace save, viewport hooks, settings broadcasts, buffer
/// close cascades). The preview is a *transient render artefact*,
/// not a real split — none of those code paths should see it.
///
/// The phantom buffer is not in `SplitManager`'s tree either, so
/// it's invisible to focus rotation (`Alt+]`/`Alt+[`), tab drag
/// drop zones, hit testing, and `find_leaf_by_role` queries.
#[derive(Debug)]
pub struct OverlayPreviewState {
    /// Buffer currently displayed in the preview pane.
    pub buffer_id: BufferId,
    /// View state (cursor, viewport, folds, view mode, …) used by
    /// the renderer's per-leaf pipeline.
    pub view_state: crate::view::split::SplitViewState,
    /// Buffers we loaded only to feed the preview pane. On overlay
    /// close we close these via the standard `close_buffer` path.
    /// Buffers the user already had open are *not* in this set —
    /// dismissing the overlay never disturbs them.
    pub loaded_buffers: HashSet<BufferId>,
    /// When true, the preview pane renders empty (just its frame). Set
    /// when the current query has no selectable result so a stale match
    /// doesn't keep showing after the result list clears. Kept as a flag
    /// (rather than dropping the whole state) so `loaded_buffers` stays
    /// tracked for cleanup and the buffer can be re-shown on the next
    /// match without reloading.
    pub blanked: bool,
    /// The match byte-offset the preview viewport was last centred on
    /// (issue #2119). The renderer recentres only when this changes (a new
    /// selected result), so a mouse-wheel scroll of the preview isn't undone
    /// by the next frame's recenter.
    pub centered_byte: Option<usize>,
}
