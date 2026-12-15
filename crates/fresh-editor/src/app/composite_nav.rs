//! What a composite (side-by-side diff) view does with a key, a click, a
//! hunk jump or a line to show: the composite's alignment and one view's
//! state, changed by the editor's own rules.
//!
//! A function of the composite, its view state, the view's size and its
//! source lines, so that the two places a composite is shown run the same
//! code: the editor's window (`composite_buffer_actions`, its sources the
//! window's buffers) and the workspace server, which lays out the
//! composites of a client that draws them itself (the web client:
//! `workspace_server::host::composites`, its sources the texts the client
//! sent).
//!
//! Composite buffers re-implement cursor movement and selection rather than
//! routing to the underlying source buffers: their rows are display rows,
//! with padding rows where a pane has no line, a cursor shared by every
//! pane, and a horizontal scroll that keeps the panes side by side.

use crate::input::keybindings::Action;
use crate::model::composite_buffer::{
    AlignedRow, CompositeBuffer, CompositeLayout, DiffHunk, GutterStyle, LineAlignment, PaneStyle,
    RowType, SourcePane,
};
use crate::model::event::BufferId;
use crate::view::composite_view::{CompositeViewState, PaneLayout, PANE_GUTTER_WIDTH};
use unicode_segmentation::UnicodeSegmentation;

/// The rows a composite draws above its content: one, the panes' labels.
pub(crate) const COMPOSITE_HEADER_HEIGHT: u16 = 1;

/// Line `line` (0-indexed) of pane `pane`'s source, with its line break, as
/// the source's `TextBuffer::get_line` gives it; `None` where it has none.
pub(crate) type SourceLines<'a> = &'a dyn Fn(usize, usize) -> Option<Vec<u8>>;

/// Each pane's file's paragraph direction (bidi), by pane; a pane past the
/// end is `auto`.
pub(crate) type PaneDirections<'a> = &'a [fresh_core::bidi::ParagraphMode];

fn pane_direction(directions: PaneDirections, pane: usize) -> fresh_core::bidi::ParagraphMode {
    directions.get(pane).copied().unwrap_or_default()
}

/// The size a composite is shown at: the rows of content below its header,
/// and its whole width (`None` before it was ever laid out: nothing scrolls
/// sideways then).
#[derive(Debug, Clone, Copy)]
pub(crate) struct CompositeSize {
    pub viewport_height: usize,
    pub width: Option<u16>,
}

/// The line under the cursor, for a movement along it.
struct CursorLineInfo {
    content: String,
    /// The cells a caret may rest at on this line — see [`caret_columns`].
    columns: Vec<usize>,
    /// The line's width in cells: the last column a caret may rest at.
    length: usize,
    /// How many columns of text the focused pane shows beside its gutter.
    text_width: usize,
}

/// The cells a caret may rest at on `line`: the cell each grapheme cluster
/// starts at, then the line's full width.
///
/// **A composite cursor column is a cell column.** It is what the renderer
/// matches it against when it paints the caret (`pane_row` walks cells), what
/// `reveal_cursor_column` scrolls by, and what a click arrives as. Stepping it
/// one grapheme at a time instead moved the caret half a glyph at a time
/// across a row of wide ones, and every other step left it on a continuation
/// cell, which no cluster starts at — so the caret was not painted at all
/// (issue #3956).
fn caret_columns(line: &str) -> Vec<usize> {
    let mut columns = Vec::new();
    let mut col = 0;
    for (_, _, width) in crate::primitives::display_width::clusters(line) {
        columns.push(col);
        col += width;
    }
    columns.push(col);
    columns
}

/// The grapheme index a caret column names. The word finders above step
/// graphemes, while a caret rests in cells, so the two meet here.
fn grapheme_index_at_column(columns: &[usize], column: usize) -> usize {
    columns.partition_point(|&c| c < column)
}

/// The cell the grapheme at `index` starts at — the inverse of
/// [`grapheme_index_at_column`], clamped to the line's width.
fn column_at_grapheme_index(columns: &[usize], index: usize) -> usize {
    columns
        .get(index)
        .copied()
        .unwrap_or_else(|| columns.last().copied().unwrap_or(0))
}

/// Direction for cursor movement
#[derive(Clone, Copy)]
enum CursorMovement {
    Up,
    Down,
    Left,
    Right,
    LineStart,
    LineEnd,
    WordLeft,
    WordRight,
    WordEnd, // Move to end of current word
}

/// Find the previous word boundary position in a line
fn find_word_boundary_left(line: &str, from_column: usize) -> usize {
    let graphemes: Vec<&str> = line.graphemes(true).collect();
    let mut pos = from_column;
    // Skip spaces going left
    while pos > 0
        && graphemes
            .get(pos.saturating_sub(1))
            .is_some_and(|g| g.chars().all(|c| c.is_whitespace()))
    {
        pos -= 1;
    }
    // Skip word chars going left
    while pos > 0
        && graphemes
            .get(pos.saturating_sub(1))
            .is_some_and(|g| !g.chars().all(|c| c.is_whitespace()))
    {
        pos -= 1;
    }
    pos
}

/// Find the next word boundary position in a line
fn find_word_boundary_right(line: &str, from_column: usize, line_length: usize) -> usize {
    let graphemes: Vec<&str> = line.graphemes(true).collect();
    let mut pos = from_column;
    // Skip word chars going right
    while pos < graphemes.len() && !graphemes[pos].chars().all(|c| c.is_whitespace()) {
        pos += 1;
    }
    // Skip spaces going right
    while pos < graphemes.len() && graphemes[pos].chars().all(|c| c.is_whitespace()) {
        pos += 1;
    }
    pos.min(line_length)
}

/// Find the end of the current word (or end of next word if on whitespace)
fn find_word_end_right(line: &str, from_column: usize, line_length: usize) -> usize {
    let graphemes: Vec<&str> = line.graphemes(true).collect();
    let mut pos = from_column;

    // If on whitespace, skip it first
    while pos < graphemes.len() && graphemes[pos].chars().all(|c| c.is_whitespace()) {
        pos += 1;
    }

    // If on punctuation, consume it
    if pos < graphemes.len()
        && !graphemes[pos]
            .chars()
            .any(|c| c.is_alphanumeric() || c == '_')
        && !graphemes[pos].chars().all(|c| c.is_whitespace())
    {
        while pos < graphemes.len()
            && !graphemes[pos]
                .chars()
                .any(|c| c.is_alphanumeric() || c == '_')
            && !graphemes[pos].chars().all(|c| c.is_whitespace())
        {
            pos += 1;
        }
    } else {
        // Skip word chars (alphanumeric + underscore)
        while pos < graphemes.len()
            && graphemes[pos]
                .chars()
                .any(|c| c.is_alphanumeric() || c == '_')
        {
            pos += 1;
        }
    }

    pos.min(line_length)
}

/// A source line's text as the cursor walks it: without its line break.
fn visible_text(bytes: &[u8]) -> String {
    let s = String::from_utf8_lossy(bytes).to_string();
    // Strip trailing newline - cursor shouldn't go past end of visible content
    s.trim_end_matches('\n').trim_end_matches('\r').to_string()
}

/// The cell (counted from `left_column`, itself a cell column) drawn at
/// visual column `visual_col` of a pane row `cols` wide showing `line` from
/// `left_column`, as `render_composite` lays it out: reordered (bidi) when
/// the line has right-to-left text, its padding on the left of a
/// right-to-left line. Past the text: its end.
fn logical_col_at(
    line: &str,
    mode: fresh_core::bidi::ParagraphMode,
    left_column: usize,
    visual_col: usize,
    cols: usize,
) -> usize {
    use crate::primitives::display_width::clusters;
    use fresh_core::bidi;
    if !bidi::enabled() {
        return visual_col;
    }
    let rtl = bidi::line_is_rtl(line, mode);
    if !rtl && !bidi::has_rtl(line) {
        return visual_col;
    }
    // The clusters shown from `left_column`, each with the cell it starts
    // at (counted from `left_column`) and its width: only those `pane_row`
    // draws in `cols`, so the order below is the one on screen rather than
    // the whole line's.
    let mut units: Vec<&str> = Vec::new();
    let mut starts: Vec<usize> = Vec::new();
    let mut widths: Vec<usize> = Vec::new();
    let mut col = 0usize;
    let mut used = 0usize;
    for (_, g, w) in clusters(line) {
        if col >= left_column {
            if used >= cols {
                break;
            }
            units.push(g);
            starts.push(col - left_column);
            widths.push(w);
            used += w;
        }
        col += w;
    }
    units.extend(std::iter::repeat_n(" ", cols.saturating_sub(used)));
    widths.extend(std::iter::repeat_n(1, cols.saturating_sub(used)));
    let Some(order) = bidi::reorder_units(&units, rtl) else {
        return visual_col;
    };
    let mut at = 0usize;
    for &li in &order.order {
        if visual_col < at + widths[li] {
            return starts.get(li).copied().unwrap_or(used);
        }
        at += widths[li];
    }
    used
}

/// The line under the cursor in the focused pane (empty on a padding row).
fn cursor_line_info(
    composite: &CompositeBuffer,
    vs: &CompositeViewState,
    lines: SourceLines,
    size: CompositeSize,
) -> CursorLineInfo {
    let pane_line = composite
        .alignment
        .get_row(vs.cursor_row)
        .and_then(|row| row.get_pane_line(vs.focused_pane));
    let content = pane_line
        .and_then(|line_ref| lines(vs.focused_pane, line_ref.line))
        .map(|b| visible_text(&b))
        .unwrap_or_default();
    let columns = caret_columns(&content);
    let length = columns.last().copied().unwrap_or(0);
    // The panes are laid out across the composite's width; before the first
    // layout there is no width to scroll within, and nothing scrolls.
    let text_width = size
        .width
        .map(|w| PaneLayout::new(composite, w).text_width(vs.focused_pane))
        .unwrap_or(0);
    CursorLineInfo {
        content,
        columns,
        length,
        text_width,
    }
}

/// Apply a cursor movement to a composite view state
fn apply_cursor_movement(
    composite: &CompositeBuffer,
    vs: &mut CompositeViewState,
    movement: CursorMovement,
    lines: SourceLines,
    size: CompositeSize,
) {
    let line_info = cursor_line_info(composite, vs, lines, size);
    let viewport_height = size.viewport_height;
    let max_row = composite.row_count().saturating_sub(1);
    let is_vertical = matches!(movement, CursorMovement::Up | CursorMovement::Down);
    let mut wrapped_to_new_line = false;

    match movement {
        CursorMovement::Down => {
            vs.move_cursor_down(max_row, viewport_height);
        }
        CursorMovement::Up => {
            vs.move_cursor_up(viewport_height);
        }
        CursorMovement::Left => {
            if vs.cursor_column > 0 {
                vs.move_cursor_left(&line_info.columns);
            } else if vs.cursor_row > 0 {
                wrapped_to_new_line = wrap_cursor_to_prev_content_row(vs, composite);
            }
        }
        CursorMovement::Right => {
            if vs.cursor_column < line_info.length {
                vs.move_cursor_right(&line_info.columns, line_info.text_width);
            } else if vs.cursor_row < max_row {
                wrap_cursor_to_next_content_row(vs, composite, max_row, viewport_height);
            }
        }
        CursorMovement::LineStart => {
            vs.move_cursor_to_line_start();
        }
        CursorMovement::LineEnd => {
            vs.move_cursor_to_line_end(line_info.length, line_info.text_width);
        }
        CursorMovement::WordLeft => {
            let from = grapheme_index_at_column(&line_info.columns, vs.cursor_column);
            let new_col = column_at_grapheme_index(
                &line_info.columns,
                find_word_boundary_left(&line_info.content, from),
            );
            if new_col < vs.cursor_column {
                vs.cursor_column = new_col;
                vs.sticky_column = new_col;
                vs.reveal_cursor_column(line_info.text_width);
            } else if vs.cursor_row > 0 {
                wrapped_to_new_line = wrap_cursor_to_prev_content_row(vs, composite);
            }
        }
        CursorMovement::WordRight => {
            let from = grapheme_index_at_column(&line_info.columns, vs.cursor_column);
            let new_col = column_at_grapheme_index(
                &line_info.columns,
                find_word_boundary_right(
                    &line_info.content,
                    from,
                    line_info.columns.len().saturating_sub(1),
                ),
            );
            if new_col > vs.cursor_column {
                vs.cursor_column = new_col;
                vs.sticky_column = new_col;
                vs.reveal_cursor_column(line_info.text_width);
            } else if vs.cursor_row < max_row {
                wrap_cursor_to_next_content_row(vs, composite, max_row, viewport_height);
            }
        }
        CursorMovement::WordEnd => {
            let from = grapheme_index_at_column(&line_info.columns, vs.cursor_column);
            let new_col = column_at_grapheme_index(
                &line_info.columns,
                find_word_end_right(
                    &line_info.content,
                    from,
                    line_info.columns.len().saturating_sub(1),
                ),
            );
            if new_col > vs.cursor_column {
                vs.cursor_column = new_col;
                vs.sticky_column = new_col;
                vs.reveal_cursor_column(line_info.text_width);
            } else if vs.cursor_row < max_row {
                wrap_cursor_to_next_content_row(vs, composite, max_row, viewport_height);
            }
        }
    }

    // For vertical movement or line wrap, get line info for the NEW row and
    // clamp/set cursor column
    if is_vertical || wrapped_to_new_line {
        let new_line_info = cursor_line_info(composite, vs, lines, size);
        if wrapped_to_new_line
            && matches!(movement, CursorMovement::Left | CursorMovement::WordLeft)
        {
            // Wrapping left goes to end of previous line
            vs.cursor_column = new_line_info.length;
            vs.sticky_column = new_line_info.length;
            vs.reveal_cursor_column(new_line_info.text_width);
        } else {
            vs.clamp_cursor_to_line(&new_line_info.columns);
        }
    }
}

/// A movement, extending the selection (`extend`) or ending it.
fn cursor_movement(
    composite: &CompositeBuffer,
    vs: &mut CompositeViewState,
    movement: CursorMovement,
    extend: bool,
    lines: SourceLines,
    size: CompositeSize,
) {
    if extend {
        // Start visual selection if extending and not already in visual mode
        if !vs.visual_mode {
            vs.start_visual_selection();
        }
    } else if vs.visual_mode {
        // Clear selection when moving without shift
        vs.clear_selection();
    }
    apply_cursor_movement(composite, vs, movement, lines, size);
}

/// What a composite did with an action it handled.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Handled {
    /// The view moved (or nothing changed).
    Moved,
    /// `Copy`: the selected rows' text of the focused pane, to put on the
    /// clipboard (none when nothing is selected).
    Copied(Option<String>),
}

/// Apply `action` to a composite view: the actions a composite handles
/// itself (moving, selecting, paging, scrolling, Tab to the next pane,
/// copying). `None` for any other action, which the caller handles as it
/// would for any buffer. `arrow_key`: the action came from the Left or
/// Right arrow, which moves the way it points on a right-to-left line.
pub(crate) fn apply_action(
    composite: &mut CompositeBuffer,
    vs: &mut CompositeViewState,
    action: &Action,
    lines: SourceLines,
    directions: PaneDirections,
    size: CompositeSize,
    arrow_key: bool,
) -> Option<Handled> {
    use CursorMovement as M;
    let movement = |m: M, extend: bool| Some((m, extend));
    let moved = match action {
        // Tab switches between panes
        Action::InsertTab => {
            composite.focus_next();
            vs.focus_next_pane();
            return Some(Handled::Moved);
        }
        // Copy from the focused pane
        Action::Copy => return Some(Handled::Copied(selected_text(composite, vs, lines))),

        Action::MoveDown | Action::ViMoveDown => movement(M::Down, false),
        Action::MoveUp | Action::ViMoveUp => movement(M::Up, false),
        Action::MoveLeft | Action::MoveLeftInLine => movement(M::Left, false),
        Action::MoveRight | Action::MoveRightInLine => movement(M::Right, false),
        Action::MoveLineStart | Action::SmartHome | Action::MoveToIndentation => {
            movement(M::LineStart, false)
        }
        Action::MoveLineEnd => movement(M::LineEnd, false),
        Action::MoveWordLeft => movement(M::WordLeft, false),
        Action::MoveWordRight => movement(M::WordRight, false),
        Action::MoveWordEnd | Action::ViMoveWordEnd => movement(M::WordEnd, false),

        Action::SelectDown => movement(M::Down, true),
        Action::SelectUp => movement(M::Up, true),
        Action::SelectLeft => movement(M::Left, true),
        Action::SelectRight => movement(M::Right, true),
        Action::SelectLineStart | Action::SelectSmartHome => movement(M::LineStart, true),
        Action::SelectLineEnd => movement(M::LineEnd, true),
        Action::SelectWordLeft => movement(M::WordLeft, true),
        Action::SelectWordRight => movement(M::WordRight, true),
        Action::SelectWordEnd | Action::ViSelectWordEnd => movement(M::WordEnd, true),

        // Page navigation
        Action::MovePageDown => {
            let max_row = composite.row_count().saturating_sub(1);
            vs.page_down(size.viewport_height, max_row);
            vs.cursor_row = vs.scroll_row;
            None
        }
        Action::MovePageUp => {
            vs.page_up(size.viewport_height);
            vs.cursor_row = vs.scroll_row;
            None
        }

        // Document start/end
        Action::MoveDocumentStart => {
            vs.move_cursor_to_top();
            None
        }
        Action::MoveDocumentEnd => {
            let max_row = composite.row_count().saturating_sub(1);
            vs.move_cursor_to_bottom(max_row, size.viewport_height);
            None
        }

        // Scroll without moving cursor
        Action::ScrollDown => {
            scroll(composite, vs, 1);
            None
        }
        Action::ScrollUp => {
            scroll(composite, vs, -1);
            None
        }

        // For other actions, return None to fall through to normal handling
        _ => return None,
    };
    if let Some((m, extend)) = moved {
        // On a right-to-left line the arrows move the way they point, as
        // in the editor's own buffers.
        let horizontal = matches!(m, M::Left | M::Right | M::WordLeft | M::WordRight);
        let m = if horizontal
            && arrow_key
            && fresh_core::bidi::enabled()
            && fresh_core::bidi::line_is_rtl(
                &cursor_line_info(composite, vs, lines, size).content,
                pane_direction(directions, vs.focused_pane),
            ) {
            match m {
                M::Left => M::Right,
                M::Right => M::Left,
                M::WordLeft => M::WordRight,
                M::WordRight => M::WordLeft,
                other => other,
            }
        } else {
            m
        };
        cursor_movement(composite, vs, m, extend, lines, size);
    }
    Some(Handled::Moved)
}

/// The text of the selected rows in the focused pane, a line each (the
/// padding rows left out), without ANSI escape codes; `None` when nothing
/// is selected or the selection holds no text.
fn selected_text(
    composite: &CompositeBuffer,
    vs: &CompositeViewState,
    lines: SourceLines,
) -> Option<String> {
    let (start_row, end_row) = vs.selection_row_range()?;
    let mut text = String::new();
    for row in start_row..=end_row {
        let Some(line_ref) = composite
            .alignment
            .rows
            .get(row)
            .and_then(|r| r.get_pane_line(vs.focused_pane))
        else {
            continue;
        };
        if let Some(line_bytes) = lines(vs.focused_pane, line_ref.line) {
            if !text.is_empty() {
                text.push('\n');
            }
            // Strip trailing newline from line content to avoid double newlines
            let line_str = String::from_utf8_lossy(&line_bytes);
            text.push_str(line_str.trim_end_matches(&['\n', '\r'][..]));
        }
    }
    // Strip ANSI escape codes so the plain copy carries the visible text
    // rather than the raw control codes that ANSI-aware panes render as styling.
    let text = crate::primitives::ansi::strip_ansi_codes(&text);
    (!text.is_empty()).then_some(text)
}

/// Scroll the view by `delta` rows, clamped to the composite's rows.
pub(crate) fn scroll(composite: &CompositeBuffer, vs: &mut CompositeViewState, delta: isize) {
    let max_row = composite.row_count().saturating_sub(1);
    vs.scroll(delta, max_row);
}

/// Focus the next pane (`forward`) or the previous one.
pub(crate) fn switch_pane(
    composite: &mut CompositeBuffer,
    vs: &mut CompositeViewState,
    forward: bool,
) {
    if forward {
        composite.focus_next();
        vs.focus_next_pane();
    } else {
        composite.focus_prev();
        vs.focus_prev_pane();
    }
}

/// Put the cursor on `row`, a third of the way down the view: how a hunk
/// or a line jumped to is framed.
fn frame_row(vs: &mut CompositeViewState, row: usize, viewport_height: usize) {
    vs.cursor_row = row;
    vs.scroll_row = row.saturating_sub(viewport_height / 3);
}

/// The next hunk's header (`forward`) or the previous one's, framed. False
/// when there is none that way.
pub(crate) fn jump_hunk(
    composite: &CompositeBuffer,
    vs: &mut CompositeViewState,
    forward: bool,
    viewport_height: usize,
) -> bool {
    let target = if forward {
        composite.alignment.next_hunk_row(vs.cursor_row)
    } else {
        composite.alignment.prev_hunk_row(vs.cursor_row)
    };
    let Some(row) = target else {
        return false;
    };
    frame_row(vs, row, viewport_height);
    true
}

/// Hunk `hunk_index`'s header (0-indexed) framed: a composite's
/// `initial_focus_hunk`, applied when it is first shown.
pub(crate) fn focus_hunk(
    composite: &CompositeBuffer,
    vs: &mut CompositeViewState,
    hunk_index: usize,
    viewport_height: usize,
) {
    let target_row = composite
        .alignment
        .rows
        .iter()
        .enumerate()
        .filter(|(_, row)| row.row_type == RowType::HunkHeader)
        .nth(hunk_index)
        .map(|(i, _)| i);
    if let Some(row) = target_row {
        frame_row(vs, row, viewport_height);
    }
}

/// The row that shows line `line` (0-indexed) of pane `pane`, if any.
pub(crate) fn row_of_source_line(
    composite: &CompositeBuffer,
    pane: usize,
    line: usize,
) -> Option<usize> {
    composite
        .alignment
        .rows
        .iter()
        .position(|row| row.get_pane_line(pane).is_some_and(|r| r.line == line))
}

/// Put the cursor on the row showing line `line` of pane `pane`, framed as
/// a hunk jump is. An explicit placement supersedes the framing the
/// composite was created with (`initial_focus_hunk`), which is dropped.
/// False when the pane has no such line.
pub(crate) fn cursor_to_source_line(
    composite: &mut CompositeBuffer,
    vs: &mut CompositeViewState,
    pane: usize,
    line: usize,
    viewport_height: usize,
) -> bool {
    let Some(row) = row_of_source_line(composite, pane, line) else {
        return false;
    };
    composite.initial_focus_hunk = None;
    frame_row(vs, row, viewport_height);
    true
}

/// The focused pane, the pane count, and the 0-indexed source line each
/// pane shows on the cursor's row (`None` where it shows none: the blank
/// side of an insertion or a deletion).
///
/// The cursor can rest on a hunk-header / spacer alignment row that has no
/// source content on any pane (e.g. at the very top of the diff, before
/// the first context line). From such a row "open the file" should still
/// target a real line, so the cursor row is first resolved to the nearest
/// row that carries content — scanning down (into the hunk the header
/// introduces) before up. Rows that already have content on at least one
/// pane are used as-is.
pub(crate) fn cursor_info(
    composite: &CompositeBuffer,
    vs: &CompositeViewState,
) -> (usize, usize, Vec<Option<usize>>) {
    let pane_count = composite.sources.len();
    let row_count = composite.alignment.row_count();
    let row_has_content = |r: usize| -> bool {
        composite
            .alignment
            .get_row(r)
            .map(|row| (0..pane_count).any(|i| row.get_pane_line(i).is_some()))
            .unwrap_or(false)
    };
    let start = vs.cursor_row;
    let resolved_row = if row_has_content(start) {
        Some(start)
    } else {
        let mut found = None;
        let mut delta = 1;
        while delta < row_count {
            if start + delta < row_count && row_has_content(start + delta) {
                found = Some(start + delta);
                break;
            }
            if start >= delta && row_has_content(start - delta) {
                found = Some(start - delta);
                break;
            }
            delta += 1;
        }
        found
    };
    let row = resolved_row.and_then(|r| composite.alignment.get_row(r));
    let lines = (0..pane_count)
        .map(|i| row.and_then(|r| r.get_pane_line(i)).map(|l| l.line))
        .collect();
    (vs.focused_pane, pane_count, lines)
}

/// A click at column `x` of the composite (from its left edge) on content
/// row `content_row` (below the header, from the top of the view): the
/// pane under it takes the focus and the cursor goes to the clicked
/// column, clamped to the line. The selection ends.
pub(crate) fn click(
    composite: &mut CompositeBuffer,
    vs: &mut CompositeViewState,
    x: u16,
    content_row: usize,
    width: u16,
    lines: SourceLines,
    directions: PaneDirections,
) {
    // Which pane, and where in it: the painter's layout, built from the
    // same two inputs it was built from.
    let layout = PaneLayout::new(composite, width);
    // Right to left the panes are drawn mirrored (render_composite).
    let x = if fresh_core::bidi::ui_rtl() && layout.pane_count() > 1 {
        layout.rtl_logical_x(x)
    } else {
        x
    };
    let pane_idx = layout.pane_at(x);
    let pane_start_x = layout.pane_x(pane_idx);
    // Right to left each pane's gutter is on its right (render_composite).
    let x = if fresh_core::bidi::ui_rtl() && layout.pane_count() > 1 {
        let w = layout.widths.get(pane_idx).copied().unwrap_or(0);
        pane_start_x
            + crate::view::ui::split_rendering::gutter_logical_col(
                x.saturating_sub(pane_start_x),
                w,
                PANE_GUTTER_WIDTH,
            )
    } else {
        x
    };
    let left_column = vs
        .pane_viewports
        .get(pane_idx)
        .map_or(0, |vp| vp.left_column);
    let visual_col = x
        .saturating_sub(pane_start_x)
        .saturating_sub(PANE_GUTTER_WIDTH) as usize;
    let display_row = vs.scroll_row + content_row;
    let line = composite
        .alignment
        .get_row(display_row)
        .and_then(|row| row.get_pane_line(pane_idx))
        .and_then(|line_ref| lines(pane_idx, line_ref.line))
        .map(|bytes| visible_text(&bytes))
        .unwrap_or_default();
    let caret_cols = caret_columns(&line);
    // Convert visual column to actual column by adding horizontal scroll
    // offset (a row with right-to-left text is drawn reordered: the column
    // drawn there).
    let click_col = left_column
        + logical_col_at(
            &line,
            pane_direction(directions, pane_idx),
            left_column,
            visual_col,
            layout.text_width(pane_idx),
        );
    // The press arrives as a cell column, so it resolves to the cell the
    // cluster under it starts at — a press on the right half of a wide glyph
    // puts the caret on that glyph, as it does everywhere else in the editor,
    // rather than between the codepoints of one (issue #3956). Clamping to a
    // grapheme *count* instead stopped a press halfway along a row of wide
    // glyphs, because that count is smaller than the row is wide.
    let clamped_col = caret_cols
        .iter()
        .rev()
        .find(|&&c| c <= click_col)
        .copied()
        .unwrap_or(0);
    composite.active_pane = pane_idx;
    vs.focused_pane = pane_idx;
    vs.cursor_row = display_row;
    vs.cursor_column = clamped_col;
    vs.sticky_column = clamped_col;
    // Clear selection on click (will start fresh selection on drag)
    vs.clear_selection();
}

/// The composite a plugin asked for (`createCompositeBuffer`): its layout,
/// its panes over source buffers `buffer_ids` (in the order of
/// `opts.sources`), and its alignment from the hunks it gave, over sources
/// of `line_counts` lines (a pane's `TextBuffer::line_count`).
pub(crate) fn composite_from_options(
    id: BufferId,
    opts: &fresh_core::api::CreateCompositeBufferOptions,
    line_counts: &[usize],
) -> CompositeBuffer {
    let layout_config = &opts.layout;
    let layout = match layout_config.layout_type.as_str() {
        "stacked" => CompositeLayout::Stacked {
            spacing: layout_config.spacing.unwrap_or(1),
        },
        "unified" => CompositeLayout::Unified,
        _ => CompositeLayout::SideBySide {
            ratios: layout_config
                .ratios
                .clone()
                .unwrap_or_else(|| vec![0.5, 0.5]),
            show_separator: layout_config.show_separator,
        },
    };
    let sources: Vec<SourcePane> = opts
        .sources
        .iter()
        .map(|src| {
            let mut pane =
                SourcePane::new(BufferId(src.buffer_id), src.label.clone(), src.editable);
            if let Some(style_config) = &src.style {
                let gutter_style = match style_config.gutter_style.as_deref() {
                    Some("diff-markers") => GutterStyle::DiffMarkers,
                    Some("both") => GutterStyle::Both,
                    Some("none") => GutterStyle::None,
                    _ => GutterStyle::LineNumbers,
                };
                // Convert [u8; 3] arrays to (u8, u8, u8) tuples
                let to_tuple = |arr: [u8; 3]| (arr[0], arr[1], arr[2]);
                pane.style = PaneStyle {
                    add_bg: style_config.add_bg.map(to_tuple),
                    remove_bg: style_config.remove_bg.map(to_tuple),
                    modify_bg: style_config.modify_bg.map(to_tuple),
                    gutter_style,
                };
            }
            pane
        })
        .collect();
    let mut composite =
        CompositeBuffer::new(id, opts.name.clone(), opts.mode.clone(), layout, sources);
    if let Some(hunks) = &opts.hunks {
        composite.set_alignment(alignment_of(hunks, line_counts));
    }
    composite.initial_focus_hunk = opts.initial_focus_hunk;
    composite
}

/// The alignment of a plugin's hunks over two sources of `line_counts`
/// lines (old, then new; a missing count is none).
pub(crate) fn alignment_of(
    hunks: &[fresh_core::api::CompositeHunk],
    line_counts: &[usize],
) -> LineAlignment {
    let diff_hunks: Vec<DiffHunk> = hunks
        .iter()
        .map(|h| {
            DiffHunk::new(h.old_start, h.old_count, h.new_start, h.new_count)
                .with_ops(h.ops.clone())
        })
        .collect();
    let count = |i: usize| line_counts.get(i).copied().unwrap_or(0);
    LineAlignment::from_hunks(&diff_hunks, count(0), count(1))
}

/// The changed characters of each pane's line on a modification row, as
/// char index ranges (`compute_inline_diff` of the old and the new line,
/// each with its line break); none on any other row, or where a pane's
/// line is unavailable.
pub(crate) fn row_inline_diffs(
    aligned_row: &AlignedRow,
    pane_count: usize,
    lines: SourceLines,
) -> Vec<Vec<std::ops::Range<usize>>> {
    if aligned_row.row_type != RowType::Modification {
        return vec![Vec::new(); pane_count];
    }
    let line_contents: Vec<Option<String>> = (0..pane_count)
        .map(|pane_idx| {
            let line_ref = aligned_row.get_pane_line(pane_idx)?;
            lines(pane_idx, line_ref.line).map(|line| String::from_utf8_lossy(&line).to_string())
        })
        .collect();
    if let [Some(old_text), Some(new_text), ..] = line_contents.as_slice() {
        let (old_ranges, new_ranges) =
            crate::view::ui::split_rendering::compute_inline_diff(old_text, new_text);
        return vec![old_ranges, new_ranges];
    }
    vec![Vec::new(); pane_count]
}

/// Scan upward from the row just above the cursor to the nearest row whose
/// focused pane has content, move the cursor there, and scroll up if needed.
/// Returns whether the cursor actually wrapped. Callers must ensure
/// `cursor_row > 0` before calling.
fn wrap_cursor_to_prev_content_row(
    view_state: &mut CompositeViewState,
    composite: &CompositeBuffer,
) -> bool {
    let focused_pane = view_state.focused_pane;
    let has_content = |row: usize| {
        composite
            .alignment
            .get_row(row)
            .is_some_and(|r| r.get_pane_line(focused_pane).is_some())
    };

    let mut target_row = view_state.cursor_row - 1;
    while target_row > 0 && !has_content(target_row) {
        target_row -= 1;
    }
    if !has_content(target_row) {
        return false;
    }

    view_state.cursor_row = target_row;
    if view_state.cursor_row < view_state.scroll_row {
        view_state.scroll_row = view_state.cursor_row;
    }
    true
}

/// Scan downward from the row just below the cursor to the nearest row (before
/// `max_row`) whose focused pane has content, move the cursor to its start,
/// reset horizontal scroll across panes, and scroll down if needed. Returns
/// whether the cursor actually wrapped. Callers must ensure `cursor_row <
/// max_row` before calling.
fn wrap_cursor_to_next_content_row(
    view_state: &mut CompositeViewState,
    composite: &CompositeBuffer,
    max_row: usize,
    viewport_height: usize,
) -> bool {
    let focused_pane = view_state.focused_pane;
    let has_content = |row: usize| {
        composite
            .alignment
            .get_row(row)
            .is_some_and(|r| r.get_pane_line(focused_pane).is_some())
    };

    let mut target_row = view_state.cursor_row + 1;
    while target_row < max_row && !has_content(target_row) {
        target_row += 1;
    }
    if !has_content(target_row) {
        return false;
    }

    view_state.cursor_row = target_row;
    view_state.cursor_column = 0;
    view_state.sticky_column = 0;
    if view_state.cursor_row >= view_state.scroll_row + viewport_height {
        view_state.scroll_row = view_state.cursor_row.saturating_sub(viewport_height - 1);
    }
    // Reset horizontal scroll for ALL panes so the wrapped line starts flush.
    for viewport in &mut view_state.pane_viewports {
        viewport.left_column = 0;
    }
    true
}
