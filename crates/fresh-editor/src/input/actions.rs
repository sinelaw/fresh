//! Action to event conversion - translates high-level actions into buffer events

use crate::input::edit_rules::{
    apply_edit_rules, cursor_languages, CursorLanguages, LanguageLookup, RegionLanguage,
};
use crate::input::keybindings::Action;
use crate::input::line_move::{move_lines, LineMoveDirection};
use crate::model::buffer::{Buffer, LineEnding};
use crate::model::buffer_position::{byte_to_2d, pos_2d_to_byte};
use crate::model::cursor::{Cursor, Cursors, Position2D, SelectionMode};
use crate::model::event::{CursorId, EditText, Event};
use crate::model::virtual_space::{
    cursor_virtual_columns, cursor_virtual_lines, line_width_at_content_end,
};
use crate::primitives::display_width::{byte_offset_at_visual_column, str_width};
use crate::primitives::highlighter::HighlightCategory;
use crate::primitives::indent_pattern::PatternIndentCalculator;
use crate::primitives::word_navigation::{
    find_vi_word_end, find_word_end, find_word_end_right, find_word_start, find_word_start_left,
    find_word_start_right,
};
use crate::state::EditorState;
use fresh_core::api::EditRuleTrigger;
use fresh_core::edit_rules::{EditRuleRegistry, RuleReach};
use std::ops::Range;

/// Direction for block selection movement
#[derive(Debug, Clone, Copy)]
enum BlockDirection {
    Left,
    Right,
    Up,
    Down,
}

/// Calculate the visual column (display width) at the cursor position.
/// Returns (visual_column, byte_column_within_line).
/// How far the vertical motions search for a line boundary.
///
/// Down asks "where does the next line start", Up asks "where did this one",
/// and the column math asks "how wide is the text before the cursor". Each is a
/// bounded question about the neighbourhood of the cursor; unbounded, each is a
/// scan of everything above or below it on a file that is one long line, paid
/// per keypress. Past the bound there is no line above or below to move to,
/// which is the truth for such a file.
///
/// Sized at the chunk the file is loaded in, so the search costs at most one
/// chunk's worth of scanning over bytes that had to be read anyway — and the
/// piece tree remembers what each chunk holds, so asking twice costs once. A
/// tighter bound is not free: a file of hundred-kilobyte lines — minified
/// JavaScript, a log with embedded payloads — has real lines above and below
/// the cursor, and a search that stops short of them makes the arrow keys do
/// nothing at all.
const VERTICAL_MOVE_SCAN_BYTES: usize = fresh_editor_core::model::buffer::LOAD_CHUNK_SIZE;

/// How much of the target line is read to place a column on it.
///
/// Separate from the search bound above because this one materialises text.
/// A goal column is a screen column, so four bytes each plus a terminator
/// covers any of them; the cap only binds when something has asked for a
/// column further right than any pane can show.
const VERTICAL_MOVE_READ_BYTES: usize = 64 * 1024;

/// The next logical line after `pos`: its start, and as much of its text as a
/// goal column that far along could need.
///
/// `None` when no line break lies within [`VERTICAL_MOVE_SCAN_BYTES`] — there
/// is no line below, so a downward motion has nowhere to go.
fn next_logical_line(
    buffer: &mut Buffer,
    pos: usize,
    goal_visual_column: usize,
) -> Option<(usize, String)> {
    let start = buffer.next_line_start_within(pos, VERTICAL_MOVE_SCAN_BYTES)?;
    Some((
        start,
        line_text_for_column(buffer, start, goal_visual_column),
    ))
}

/// Start of the logical line containing `pos`.
///
/// Unbounded, deliberately, and unlike every other line-boundary search on
/// this path. The bounded ones answer questions about layout — "is there a row
/// below", "how far down is the cursor" — where "not within reach" is a usable
/// answer and the budget keeps a keypress off the whole file. `Home` is not
/// that question. It names a position, that position exists, and an answer
/// bounded by how far the search felt like looking is simply wrong: it puts the
/// caret in the middle of the line and takes a second press to leave.
///
/// The cost is a scan of the line above the cursor, once. The piece tree
/// records what the scan crosses, so asking again is answered from metadata.
fn logical_line_start(buffer: &mut Buffer, pos: usize) -> usize {
    // A cap of the whole buffer cannot run out, so `None` is unreachable here
    // — the search returns 0 once its floor reaches the start of the buffer.
    let len = buffer.len();
    logical_line_start_within(buffer, pos, len).unwrap_or(0)
}

/// [`logical_line_start`], looking no further back than `cap` bytes: `None`
/// when the line starts further back than that.
pub(crate) fn logical_line_start_within(
    buffer: &mut Buffer,
    pos: usize,
    cap: usize,
) -> Option<usize> {
    buffer.prev_line_start_within(pos, cap)
}

/// The byte `End` rests on for the line containing `pos`: the first byte of the
/// line's terminator, or the end of the buffer for a line that has none.
///
/// Unbounded for the same reason as [`logical_line_start`]. It is also why this
/// does not go through the line *reader*: that hands back a long line in
/// hundred-kilobyte pieces, and a piece boundary is a read budget, not the end
/// of anything — `End` on a file that is one long line landed on byte 100,000,
/// which is the cap's value and no part of the document's structure.
fn logical_line_end(buffer: &mut Buffer, pos: usize) -> usize {
    // A cap of the whole buffer always reaches its end, so `None` is
    // unreachable here.
    let len = buffer.len();
    logical_line_end_within(buffer, pos, len).map_or(len, |(end, _)| end)
}

/// [`logical_line_end`], looking no further ahead than `cap` bytes, with where
/// the next line starts: `(end, next)`, `next` being one past the line's
/// terminator, or the end of the buffer on a line that has none. `None` when
/// the line runs further than `cap` bytes past `pos`.
///
/// A `pos` between the `\r` and `\n` of a CRLF pair is inside the terminator:
/// the line still ends on the `\r`, so `end` is then before `pos`.
pub(crate) fn logical_line_end_within(
    buffer: &mut Buffer,
    pos: usize,
    cap: usize,
) -> Option<(usize, usize)> {
    let len = buffer.len();
    let Some(next_line) = buffer.next_line_start_within(pos, cap) else {
        // No line break within reach. When the reach got to the end of the
        // buffer the line ends where the buffer does; otherwise the search
        // can't tell that from "didn't reach".
        return (len.saturating_sub(pos) <= cap).then_some((len, len));
    };
    // `next_line` is one past the terminator. Step back over it — over both
    // bytes of a CRLF pair — so the caret rests on the terminator's first byte.
    let mut end = next_line.saturating_sub(1);
    if end > 0
        && buffer
            .get_text_range_mut(end.saturating_sub(1), 1)
            .is_ok_and(|b| b.first() == Some(&b'\r'))
    {
        end -= 1;
    }
    Some((end, next_line))
}

/// What lies above the cursor's line, for a vertical motion.
enum LineAbove {
    /// Start of the line above, and as much of its text as a goal column that
    /// far along could need.
    Found(usize, String),
    /// The cursor is on the first line of the buffer; there is nothing above.
    TopOfBuffer,
    /// The line above begins further back than [`VERTICAL_MOVE_SCAN_BYTES`].
    /// Not the top of the buffer, and not somewhere a keypress can afford to
    /// go looking for.
    OutOfReach,
}

/// The logical line before `pos`.
///
/// The mirror of [`next_logical_line`], and bounded for the same reason: asking
/// the line iterator to walk back to the previous line reads the previous line,
/// and on a file whose lines are hundreds of kilobytes that is the whole cost
/// of an arrow key.
fn previous_logical_line(buffer: &mut Buffer, pos: usize, goal_visual_column: usize) -> LineAbove {
    let Some(this_line) = buffer.prev_line_start_within(pos, VERTICAL_MOVE_SCAN_BYTES) else {
        return LineAbove::OutOfReach;
    };
    if this_line == 0 {
        return LineAbove::TopOfBuffer;
    }
    // One byte back from this line's start is its predecessor's terminator, so
    // the same search from there lands on the line above.
    match buffer.prev_line_start_within(this_line - 1, VERTICAL_MOVE_SCAN_BYTES) {
        Some(start) => LineAbove::Found(
            start,
            line_text_for_column(buffer, start, goal_visual_column),
        ),
        None => LineAbove::OutOfReach,
    }
}

/// As much of the line at `line_start` as landing on `goal_visual_column`
/// needs: the column in bytes at worst four bytes per column, plus room for the
/// terminator. A caller mapping a column onto a line never looks past that, and
/// on a line of millions of columns reading the rest is the whole cost.
fn line_text_for_column(
    buffer: &mut Buffer,
    line_start: usize,
    goal_visual_column: usize,
) -> String {
    let want = goal_visual_column
        .saturating_mul(4)
        .saturating_add(8)
        .min(VERTICAL_MOVE_READ_BYTES);
    let end = line_start.saturating_add(want).min(buffer.len());
    // A read that loads. `slice_bytes` hands back nothing at all for a region
    // that has not been faulted in yet — which, on the lazily-loaded large
    // files this bound exists for, is most of the file — and an empty line maps
    // every goal column to zero.
    let bytes = buffer
        .get_text_range_mut(line_start, end.saturating_sub(line_start))
        .unwrap_or_default();
    let text = String::from_utf8_lossy(&bytes).into_owned();
    match text.find('\n') {
        Some(i) => text[..=i].to_string(),
        None => text,
    }
}

fn calculate_visual_column(
    buffer: &mut Buffer,
    cursor_position: usize,
    _estimated_line_length: usize,
) -> (usize, usize) {
    // Only the text *before* the cursor decides its column, so read that and
    // nothing else. Asking the line iterator for "the line" read a 100 KB piece
    // of it — on every arrow key, several times per press.
    let Some(current_line_start) =
        buffer.prev_line_start_within(cursor_position, VERTICAL_MOVE_SCAN_BYTES)
    else {
        // The line began further back than the scan: no column worth
        // reporting, and the caller only uses it as a goal to preserve.
        return (0, 0);
    };
    let byte_column = cursor_position.saturating_sub(current_line_start);
    if byte_column == 0 {
        return (0, 0);
    }
    // Loading, for the same reason: a prefix read as empty reports column 0,
    // and the column is what the next Up or Down aims at.
    let prefix = buffer
        .get_text_range_mut(current_line_start, byte_column)
        .unwrap_or_default();
    let prefix = String::from_utf8_lossy(&prefix);
    (str_width(&prefix), byte_column)
}

/// Pattern for matching line ending characters (\r and \n)
const LINE_ENDING_CHARS: &[char] = &['\r', '\n'];

/// Get the length of line content excluding line ending characters (\r and \n).
/// Handles CRLF, LF, and CR line endings.
fn content_len_without_line_ending(content: &str) -> usize {
    content.trim_end_matches(LINE_ENDING_CHARS).len()
}

/// In vi NORMAL mode the caret may not rest past a line's last character.
///
/// Given a destination line (its start offset and full content, line ending
/// included) and a tentative byte position on that line, clamp the position to
/// the start of the line's last character — or to the line start for an empty
/// line. Used by the vi-aware vertical motions so `j`/`k` onto a shorter line
/// land on the last char (like Vim) instead of one past it.
fn clamp_to_last_char_on_line(line_start: usize, line_content: &str, pos: usize) -> usize {
    let line_len = content_len_without_line_ending(line_content);
    let last_char_pos = line_content[..line_len]
        .char_indices()
        .next_back()
        .map(|(i, _)| line_start + i)
        .unwrap_or(line_start);
    pos.min(last_char_pos)
}

fn find_paragraph_up(buffer: &mut Buffer, pos: usize, estimated_line_length: usize) -> usize {
    let mut iter = buffer.line_iterator(pos, estimated_line_length);
    let mut found_pos = None;
    while let Some((line_start, line_content)) = iter.prev() {
        let trimmed = line_content.trim_end_matches(['\n', '\r']);
        if trimmed.is_empty() {
            found_pos = Some(line_start);
            break;
        }
    }
    found_pos.unwrap_or(0)
}

#[derive(Debug, Clone, Copy)]
struct ParagraphDownTarget {
    position: usize,
    reached_eof: bool,
}

fn find_paragraph_down(buffer: &mut Buffer, pos: usize, estimated_line_length: usize) -> usize {
    find_paragraph_down_target(buffer, pos, estimated_line_length).position
}

fn find_paragraph_down_target(
    buffer: &mut Buffer,
    pos: usize,
    estimated_line_length: usize,
) -> ParagraphDownTarget {
    let buffer_len = buffer.len();
    let mut iter = buffer.line_iterator(pos, estimated_line_length);
    iter.next_line();
    while let Some((line_start, line_content)) = iter.next_line() {
        if is_virtual_trailing_line(buffer_len, line_start, &line_content) {
            break;
        }

        let trimmed = line_content.trim_end_matches(['\n', '\r']);
        if trimmed.is_empty() {
            return ParagraphDownTarget {
                position: line_start,
                reached_eof: false,
            };
        }
    }

    ParagraphDownTarget {
        position: paragraph_down_eof_position(buffer),
        reached_eof: true,
    }
}

fn is_virtual_trailing_line(buffer_len: usize, line_start: usize, line_content: &str) -> bool {
    // Vim's findpar() never sees a synthetic line after a final newline: when
    // curr moves past b_ml.ml_line_count it backs up to the last real line and
    // then places the cursor on that line's final character. Fresh's
    // line_iterator intentionally emits that synthetic trailing line, so map it
    // back to Vim's EOF branch here.
    line_start == buffer_len && line_content.is_empty()
}

fn paragraph_down_eof_position(buffer: &Buffer) -> usize {
    let len = buffer.len();
    if len == 0 {
        return 0;
    }

    let mut content_end = len;
    if buffer
        .slice_bytes(content_end.saturating_sub(1)..content_end)
        .first()
        == Some(&b'\n')
    {
        content_end = content_end.saturating_sub(1);
        if content_end > 0
            && buffer
                .slice_bytes(content_end.saturating_sub(1)..content_end)
                .first()
                == Some(&b'\r')
        {
            content_end = content_end.saturating_sub(1);
        }
    } else if buffer
        .slice_bytes(content_end.saturating_sub(1)..content_end)
        .first()
        == Some(&b'\r')
    {
        content_end = content_end.saturating_sub(1);
    }

    if content_end == 0 {
        0
    } else {
        buffer.prev_grapheme_boundary(content_end)
    }
}

fn paragraph_down_selection_position(
    buffer: &mut Buffer,
    pos: usize,
    estimated_line_length: usize,
) -> usize {
    let target = find_paragraph_down_target(buffer, pos, estimated_line_length);
    if target.reached_eof {
        return buffer.len();
    }

    let target = target.position;
    if target < buffer.len()
        && !matches!(
            buffer.slice_bytes(target..target + 1).first(),
            Some(b'\n') | Some(b'\r')
        )
    {
        buffer.next_grapheme_boundary(target)
    } else {
        target
    }
}

/// Adjust position after moving left in CRLF mode.
/// If we land on \n that's preceded by \r, skip back to the \r.
/// This ensures the cursor never sits between \r and \n.
fn adjust_position_for_crlf_left(buffer: &Buffer, pos: usize) -> usize {
    if buffer.line_ending() != LineEnding::CRLF || pos == 0 {
        return pos;
    }

    let byte_at_pos = buffer.slice_bytes(pos..pos + 1);
    if byte_at_pos.first() == Some(&b'\n') {
        let prev_byte = buffer.slice_bytes(pos.saturating_sub(1)..pos);
        if prev_byte.first() == Some(&b'\r') {
            return pos - 1; // Skip back to \r
        }
    }
    pos
}

/// Calculate next position when moving right, treating CRLF as a single unit.
/// If cursor is on \r followed by \n, skip over both.
/// Uses grapheme cluster boundaries for proper handling of combining characters.
fn next_position_for_crlf(buffer: &Buffer, pos: usize, max_pos: usize) -> usize {
    if buffer.line_ending() == LineEnding::CRLF {
        let cur_byte = buffer.slice_bytes(pos..pos + 1);
        let next_byte = buffer.slice_bytes(pos + 1..pos + 2);
        if cur_byte.first() == Some(&b'\r') && next_byte.first() == Some(&b'\n') {
            return (pos + 2).min(max_pos); // Skip both \r and \n
        }
    }
    buffer.next_grapheme_boundary(pos).min(max_pos)
}

/// Convert deletion ranges to Delete events
///
/// This is a common pattern used across many deletion actions.
/// It reads the text from each range and creates Delete events.
fn apply_deletions(
    state: &mut EditorState,
    deletions: Vec<(CursorId, Range<usize>)>,
    events: &mut Vec<Event>,
) {
    for (cursor_id, range) in deletions {
        let deleted_text = state.get_edit_text(range.start, range.end);
        events.push(Event::Delete {
            range,
            deleted_text,
            cursor_id,
        });
    }
}

/// Collect all line start positions in a given byte range
///
/// This is used for indent/dedent operations to find all lines that need
/// to be indented or dedented within a selection.
fn collect_line_starts(
    buffer: &mut Buffer,
    start_pos: usize,
    end_pos: usize,
    estimated_line_length: usize,
) -> Vec<usize> {
    let buffer_len = buffer.len();
    let mut line_starts = Vec::new();
    let mut iter = buffer.line_iterator(start_pos, estimated_line_length);

    // Collect all line starts by iterating through lines using a single iterator
    // The iterator naturally handles the trailing empty line case without infinite loops
    while let Some((line_start, _)) = iter.next_line() {
        // If the selection ends exactly at a line's start (and spans at least one line),
        // that line has no selected content and should not be included (fixes #1304).
        // When start_pos == end_pos (no selection / single point), we still include the
        // line the cursor is on.
        if line_start > end_pos || line_start > buffer_len {
            break;
        }
        if line_start == end_pos && line_start > start_pos {
            break;
        }
        line_starts.push(line_start);
    }

    line_starts
}

/// Calculate how much leading whitespace to remove from a line for dedent
///
/// Returns (chars_to_remove, deleted_text) where chars_to_remove is the number
/// of characters to delete, and deleted_text is the string being deleted.
fn calculate_leading_whitespace_removal(
    buffer: &Buffer,
    line_start: usize,
    tab_size: usize,
) -> (usize, String) {
    let buffer_len = buffer.len();
    let line_bytes = buffer.slice_bytes(line_start..buffer_len.min(line_start + tab_size + 1));

    if !line_bytes.is_empty() && line_bytes[0] == b'\t' {
        (1, "\t".to_string())
    } else {
        let spaces_to_remove = line_bytes
            .iter()
            .take(tab_size)
            .take_while(|&&b| b == b' ')
            .count();
        (spaces_to_remove, " ".repeat(spaces_to_remove))
    }
}

/// Add a MoveCursor event that clears the goal column, as indent/dedent and
/// the edit rules use to put a cursor back after their edits.
pub(crate) fn add_move_cursor_event(
    events: &mut Vec<Event>,
    cursor_id: CursorId,
    old_position: usize,
    new_position: usize,
    old_anchor: Option<usize>,
    new_anchor: Option<usize>,
    old_sticky_column: Option<usize>,
) {
    events.push(Event::MoveCursor {
        cursor_id,
        old_position,
        new_position,
        old_anchor,
        new_anchor,
        old_sticky_column,
        new_sticky_column: None,
    });
}

/// Move each cursor to the position returned by `new_pos_fn`, respecting
/// `deselect_on_move`: collapses any selection or preserves the anchor.
fn move_each_cursor(
    cursors: &Cursors,
    events: &mut Vec<Event>,
    new_pos_fn: impl FnMut(&Cursor) -> usize,
) {
    move_cursors(cursors, events, false, new_pos_fn);
}

/// [`move_each_cursor`]; with `deselect`, every selection collapses,
/// whatever the cursor's `deselect_on_move` says.
fn move_cursors(
    cursors: &Cursors,
    events: &mut Vec<Event>,
    deselect: bool,
    mut new_pos_fn: impl FnMut(&Cursor) -> usize,
) {
    for (cursor_id, cursor) in cursors.iter() {
        let new_pos = new_pos_fn(cursor);
        let new_anchor = if deselect || cursor.deselect_on_move {
            None
        } else {
            cursor.anchor
        };
        add_move_cursor_event(
            events,
            cursor_id,
            cursor.position,
            new_pos,
            cursor.anchor,
            new_anchor,
            cursor.sticky_column,
        );
    }
}

/// Like [`move_each_cursor`], but `new_pos_fn` also chooses the new sticky
/// (goal) column. Used by horizontal movement into virtual space, where the
/// byte position stays pinned at the line's content end and only the sticky
/// column advances.
fn move_each_cursor_with_sticky(
    cursors: &Cursors,
    events: &mut Vec<Event>,
    mut new_pos_fn: impl FnMut(&Cursor) -> (usize, Option<usize>),
) {
    for (cursor_id, cursor) in cursors.iter() {
        let (new_pos, new_sticky) = new_pos_fn(cursor);
        let new_anchor = if cursor.deselect_on_move {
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
            new_sticky_column: new_sticky,
        });
    }
}

/// Move each cursor to the position returned by `new_pos_fn` while extending
/// the selection (anchor stays fixed at its current location).
fn select_each_cursor(
    cursors: &Cursors,
    events: &mut Vec<Event>,
    mut new_pos_fn: impl FnMut(&Cursor) -> usize,
) {
    for (cursor_id, cursor) in cursors.iter() {
        let new_pos = new_pos_fn(cursor);
        let anchor = cursor.anchor.unwrap_or(cursor.position);
        add_move_cursor_event(
            events,
            cursor_id,
            cursor.position,
            new_pos,
            cursor.anchor,
            Some(anchor),
            cursor.sticky_column,
        );
    }
}

/// Handle block selection movement
fn block_select_action(
    state: &mut EditorState,
    cursors: &mut Cursors,
    events: &mut Vec<Event>,
    direction: BlockDirection,
) {
    // Get line count for bounds checking
    let total_lines = {
        let len = state.buffer.len();
        if len == 0 {
            1
        } else {
            state.buffer.get_line_number(len.saturating_sub(1)) + 1
        }
    };

    let vs_mode = state.buffer_settings.virtual_space;
    let block_virtual = vs_mode.block_beyond_eol();
    for (cursor_id, cursor) in cursors.iter() {
        let mut current_2d = byte_to_2d(&state.buffer, cursor.position);
        if block_virtual {
            if cursor.selection_mode == SelectionMode::Block {
                // In block mode the sticky column carries the block column,
                // which may exceed the (clipped) byte-derived column.
                if let Some(sticky) = cursor.sticky_column {
                    current_2d.column = current_2d.column.max(sticky);
                }
            } else {
                // Entering block mode from a virtual-space cursor keeps the
                // cursor's on-screen column (padding is 1 byte per column).
                current_2d.column += cursor_virtual_columns(vs_mode, &state.buffer, cursor);
            }
        }

        // If not in block mode, start block selection
        let block_anchor = if cursor.selection_mode != SelectionMode::Block {
            current_2d
        } else {
            cursor.block_anchor.unwrap_or(current_2d)
        };

        // Calculate new 2D position based on direction
        let new_2d = match direction {
            BlockDirection::Left => Position2D {
                line: current_2d.line,
                column: current_2d.column.saturating_sub(1),
            },
            BlockDirection::Right => {
                // Get current line length to bound the column
                let line_content = state.buffer.get_line(current_2d.line).unwrap_or_default();
                let line_len = if line_content.last() == Some(&b'\n') {
                    line_content.len().saturating_sub(1)
                } else {
                    line_content.len()
                };
                // With virtual space for block selections, the rectangle may
                // grow past the line end (true rectangles).
                let column = if block_virtual {
                    current_2d.column + 1
                } else {
                    (current_2d.column + 1).min(line_len)
                };
                Position2D {
                    line: current_2d.line,
                    column,
                }
            }
            BlockDirection::Up => {
                if current_2d.line > 0 {
                    Position2D {
                        line: current_2d.line - 1,
                        column: current_2d.column,
                    }
                } else {
                    current_2d
                }
            }
            BlockDirection::Down => {
                if current_2d.line + 1 < total_lines {
                    Position2D {
                        line: current_2d.line + 1,
                        column: current_2d.column,
                    }
                } else {
                    current_2d
                }
            }
        };

        // Convert new 2D position back to byte offset
        let new_byte_pos = pos_2d_to_byte(&state.buffer, new_2d);

        // Store the byte anchor for the event system (for undo/redo compatibility)
        let byte_anchor = pos_2d_to_byte(&state.buffer, block_anchor);

        events.push(Event::MoveCursor {
            cursor_id,
            old_position: cursor.position,
            new_position: new_byte_pos,
            old_anchor: cursor.anchor,
            new_anchor: Some(byte_anchor),
            old_sticky_column: cursor.sticky_column,
            new_sticky_column: Some(new_2d.column),
        });

        // Note: We need to set block selection mode after the event is processed
        // This will be done in a separate step
    }

    // Update selection mode for all cursors to Block mode
    // We need to do this directly since Event::MoveCursor doesn't support selection mode changes
    // Note: We update the cursors here to set block_anchor BEFORE the events are applied
    // This way the events will move the cursor, but the anchor remains fixed
    let buffer_ref = &state.buffer;
    cursors.map(|cursor| {
        if cursor.selection_mode != SelectionMode::Block || cursor.block_anchor.is_none() {
            let mut current_2d = byte_to_2d(buffer_ref, cursor.position);
            // Anchor the rectangle at the cursor's on-screen (possibly
            // virtual) column, matching the entry handling above.
            if block_virtual {
                current_2d.column += cursor_virtual_columns(vs_mode, buffer_ref, cursor);
            }
            cursor.start_block_selection(current_2d.line, current_2d.column);
        }
    });
}

/// Clear block selection when performing normal operations
/// This should be called when the user performs a non-block action
pub fn clear_block_selection_if_active(cursors: &mut Cursors) {
    cursors.map(|cursor| {
        if cursor.selection_mode == SelectionMode::Block {
            cursor.clear_block_selection();
        }
    });
}

/// Convert block selections to multiple cursors with normal selections.
/// Each cursor will have a selection covering that line's portion of the block.
/// This should be called before action processing so normal multi-cursor logic applies.
/// Returns events to add the new cursors (if any).
///
/// Every cursor in block mode is converted — with several cursors, a block
/// motion (`Alt+Shift+Down`) puts each of them in block mode. Converting only
/// one left the others holding the byte range from their block's anchor to
/// its head, which runs across line breaks, so the next keystroke replaced
/// whole lines.
fn convert_block_selection_to_cursors(
    state: &mut EditorState,
    cursors: &mut Cursors,
) -> (Vec<Event>, Vec<(CursorId, usize)>) {
    let mut events = Vec::new();
    let mut pads = Vec::new();

    // Every cursor with a block selection, in id order so the new cursors'
    // ids do not depend on hash order.
    let block_virtual = state.buffer_settings.virtual_space.block_beyond_eol();
    let mut blocks: Vec<(CursorId, Position2D, Position2D)> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            if !cursor.has_block_selection() {
                return None;
            }
            let block_anchor = cursor.block_anchor?;
            let mut cursor_2d = byte_to_2d(&state.buffer, cursor.position);
            // The block column (sticky) may extend past the clipped byte
            // column when virtual space is enabled for block selections.
            if block_virtual {
                if let Some(sticky) = cursor.sticky_column {
                    cursor_2d.column = cursor_2d.column.max(sticky);
                }
            }
            Some((cursor_id, block_anchor, cursor_2d))
        })
        .collect();
    blocks.sort_by_key(|(id, ..)| id.0);

    let mut next_cursor_id = cursors.next_id().0;
    for (block_cursor_id, block_anchor, cursor_2d) in blocks {
        let (cursor_positions, paddings) =
            block_line_selections(state, block_anchor, cursor_2d, block_virtual);

        // The block's own cursor takes a normal selection on the first line.
        if let Some((position, anchor)) = cursor_positions.first().copied() {
            if let Some(cursor) = cursors.get_mut(block_cursor_id) {
                cursor.position = position;
                cursor.anchor = if position != anchor {
                    Some(anchor)
                } else {
                    None
                };
                cursor.clear_block_selection();
            }
        }

        // Add new cursors for remaining lines, remembering each line's cursor
        // id so the pending pads can be attributed to their line's cursor.
        let mut line_cursor_ids: Vec<CursorId> = vec![block_cursor_id];
        for (position, anchor) in cursor_positions.iter().copied().skip(1) {
            let cursor_id = CursorId(next_cursor_id);
            next_cursor_id += 1;
            line_cursor_ids.push(cursor_id);
            events.push(Event::AddCursor {
                cursor_id,
                sticky_column: None,
                position,
                anchor: if position != anchor {
                    Some(anchor)
                } else {
                    None
                },
            });
        }

        pads.extend(
            paddings
                .into_iter()
                .map(|(line_idx, spaces)| (line_cursor_ids[line_idx], spaces)),
        );
    }

    (events, pads)
}

/// Per line of a block: `(position, anchor)` selections, and `(line index,
/// spaces)` pending pads.
type BlockLines = (Vec<(usize, usize)>, Vec<(usize, usize)>);

/// One block's rectangle, line by line: the `(position, anchor)` of the
/// normal selection each of its lines gets, and the pending pads. With
/// virtual space, a line shorter than the rectangle's left edge gets a
/// collapsed cursor at its content end plus a pad (spaces to the rectangle's
/// edge, as `(line index, spaces)`) that a following character insertion
/// materializes.
fn block_line_selections(
    state: &EditorState,
    block_anchor: Position2D,
    cursor_2d: Position2D,
    block_virtual: bool,
) -> BlockLines {
    let min_line = block_anchor.line.min(cursor_2d.line);
    let max_line = block_anchor.line.max(cursor_2d.line);
    let min_col = block_anchor.column.min(cursor_2d.column);
    let max_col = block_anchor.column.max(cursor_2d.column);

    let mut cursor_positions: Vec<(usize, usize)> = Vec::new(); // (position, anchor)
    let mut paddings: Vec<(usize, usize)> = Vec::new(); // (line_idx, spaces)

    for line in min_line..=max_line {
        let line_start = state.buffer.line_start_offset(line).unwrap_or(0);
        let line_content = state.buffer.get_line(line).unwrap_or_default();

        // Calculate line length excluding newline
        let line_len = if line_content.last() == Some(&b'\n') {
            line_content.len().saturating_sub(1)
        } else {
            line_content.len()
        };

        if block_virtual && min_col > line_len {
            let line_end = line_start + line_len;
            paddings.push((cursor_positions.len(), min_col - line_len));
            cursor_positions.push((line_end, line_end));
            continue;
        }

        // Clamp columns to actual line length
        let actual_min_col = min_col.min(line_len);
        let actual_max_col = max_col.min(line_len);

        let anchor = line_start + actual_min_col;
        let position = line_start + actual_max_col;

        cursor_positions.push((position, anchor));
    }

    (cursor_positions, paddings)
}

/// Get the matching close character for auto-pairing.
pub fn get_auto_close_char(ch: char, auto_close: bool, language: &str) -> Option<char> {
    if !auto_close {
        return None;
    }
    // Disable auto-closing quotes in plain text files
    if language == "text" && matches!(ch, '"' | '\'' | '`') {
        return None;
    }
    // Disable auto-closing single quotes in markdown (used as apostrophes)
    if matches!(language, "markdown" | "mdx") && ch == '\'' {
        return None;
    }
    match ch {
        '(' => Some(')'),
        '[' => Some(']'),
        '{' => Some('}'),
        '"' => Some('"'),
        '\'' => Some('\''),
        '`' => Some('`'),
        _ => None,
    }
}

/// Is the byte at `pos` code (not inside a comment or string)?
///
/// Sourced from the syntax highlighter's render cache — no extra parse — so the
/// indentation rules can ignore braces/keywords inside comments and strings.
/// Returns `true` (treat as code) when no scope info is cached for `pos`.
/// Whether Enter at `position` splits a `(` or `[` list opened earlier on
/// the line (`foo(a,│)`, #3798); `closer` is the byte at `position`.
fn splits_list_pair(state: &EditorState, position: usize, closer: Option<u8>) -> bool {
    // A line longer than this is not one anyone splits with Enter expecting
    // its brackets matched; bounding the scan keeps Enter cheap on it.
    const MAX_SCAN: usize = 4096;
    let from = position.saturating_sub(MAX_SCAN);
    let bytes = state.buffer.slice_bytes(from..position);
    let line = match bytes.iter().rposition(|&b| b == b'\n') {
        Some(nl) => &bytes[nl + 1..],
        None => &bytes[..],
    };
    crate::primitives::indent::IndentCalculator::splits_list_pair(line, closer)
}

fn byte_is_code(state: &EditorState, pos: usize) -> bool {
    !matches!(
        state.highlighter.category_at_position(pos),
        Some(
            crate::primitives::highlighter::HighlightCategory::Comment
                | crate::primitives::highlighter::HighlightCategory::String
        )
    )
}

/// The regex indentation rules for text in `language` (a config language
/// id; `None` for none) whose syntax is `syntax`.
///
/// A user-supplied `[languages.<id>.indent]` override is registered under the
/// *config* language id, which the syntax-name lookup can never resolve for a
/// config-only language with no grammar (e.g. a user-defined filetype). So
/// those explicit overrides are consulted first, by config id. Everything else
/// defers to the existing syntect-syntax-name path, which keeps built-in
/// languages on their established tiering (notably letting curly-brace
/// languages fall through to the C-style bracket scanner). Returns `None`
/// when no rules exist either way so the caller can fall back.
fn indent_rules_for(
    language: Option<&str>,
    syntax: Option<&str>,
) -> Option<std::sync::Arc<crate::primitives::indent_rules::IndentRules>> {
    language
        .and_then(crate::primitives::indent_rules::user_rule_for_id)
        .or_else(|| syntax.and_then(crate::primitives::indent_rules::rules_for_syntax_name))
}

/// [`indent_rules_for`] the buffer's own language and syntax.
fn buffer_indent_rules(
    state: &EditorState,
) -> Option<std::sync::Arc<crate::primitives::indent_rules::IndentRules>> {
    indent_rules_for(Some(&state.language), state.highlighter.syntax_name())
}

/// Indent for a new line split at `position` by the tiers below tree-sitter:
/// `language`'s regex rules (scope-masked), else the language-agnostic
/// heuristic, or for plain text or no language the prose one (#3165).
fn non_grammar_indent(
    state: &EditorState,
    position: usize,
    tab_size: usize,
    language: Option<&str>,
    syntax: Option<&str>,
) -> usize {
    if let Some(rules) = indent_rules_for(language, syntax) {
        return rules.calculate_indent(&state.buffer, position, tab_size, |b| {
            byte_is_code(state, b)
        });
    }
    match language {
        // `highlighter.language()` is not the signal for plain text, since a
        // grammar can still be loading.
        Some(language) if language != "text" => {
            crate::primitives::indent::IndentCalculator::calculate_indent_no_grammar(
                &state.buffer,
                position,
                tab_size,
            )
        }
        _ => crate::primitives::indent::IndentCalculator::calculate_indent_no_language(
            &state.buffer,
            position,
            tab_size,
        ),
    }
}

/// The regex indentation rules at a cursor: its embedded region's language's
/// when on a region's content line, else the buffer's.
fn indent_rules_at(
    state: &EditorState,
    region: Option<&RegionLanguage>,
) -> Option<std::sync::Arc<crate::primitives::indent_rules::IndentRules>> {
    match region {
        Some(region) => indent_rules_for(region.language.as_deref(), region.syntax.as_deref()),
        None => buffer_indent_rules(state),
    }
}

/// Closing-delimiter dedent by the regex rules at the cursor.
fn rules_dedent(
    state: &EditorState,
    region: Option<&RegionLanguage>,
    position: usize,
    ch: char,
    tab_size: usize,
) -> Option<usize> {
    let rules = indent_rules_at(state, region)?;
    rules.calculate_dedent_for_delimiter(&state.buffer, position, ch, tab_size, |b| {
        byte_is_code(state, b)
    })
}

/// Calculate the correct indent for a closing delimiter.
///
/// Tiering mirrors the Enter-indent path: a language with a *bundled*
/// tree-sitter grammar (Go, JSON(C), TypeScript, JavaScript, Templ) uses the
/// AST dedent; everything else uses the per-language regex rules tier
/// (scope-masked, keyed by syntax name), then the generic C-style bracket
/// scanner for unknown syntaxes.
///
/// On a content line of an embedded region (a fenced code block), the
/// region's language decides, as for Enter: tree-sitter parses only the
/// buffer's language.
fn calculate_closing_delimiter_indent(
    state: &mut EditorState,
    region: Option<&RegionLanguage>,
    insert_position: usize,
    ch: char,
    tab_size: usize,
) -> usize {
    if let (None, Some(language)) = (region, state.highlighter.language()) {
        if language.ts_language().is_some() {
            return state
                .indent_calculator
                .borrow_mut()
                .calculate_dedent_for_delimiter(
                    &state.buffer,
                    insert_position,
                    ch,
                    language,
                    tab_size,
                )
                .unwrap_or(0);
        }
    }
    if let Some(indent) = rules_dedent(state, region, insert_position, ch, tab_size) {
        return indent;
    }
    // No bundled grammar and no rules: language-agnostic bracket scanner.
    PatternIndentCalculator::calculate_dedent_for_delimiter(
        &state.buffer,
        insert_position,
        ch,
        tab_size,
    )
    .unwrap_or(0)
}

/// One level of indentation, as Tab inserts it.
pub(crate) fn indent_unit(use_tabs: bool, tab_size: usize) -> String {
    if use_tabs {
        "\t".to_string()
    } else {
        " ".repeat(tab_size)
    }
}

/// Convert a visual indent width to actual indent characters.
/// When `use_tabs` is true, uses tab characters; otherwise uses spaces.
/// The `indent_width` is the visual width in columns, and `tab_size` is
/// how many columns a tab character represents.
fn indent_to_string(indent_width: usize, use_tabs: bool, tab_size: usize) -> String {
    if use_tabs && tab_size > 0 {
        let num_tabs = indent_width / tab_size;
        let remaining_spaces = indent_width % tab_size;
        let mut result = "\t".repeat(num_tabs);
        if remaining_spaces > 0 {
            result.push_str(&" ".repeat(remaining_spaces));
        }
        result
    } else {
        " ".repeat(indent_width)
    }
}

/// Handle skip-over with dedent: when typing a closing delimiter that exists after cursor,
/// and the line has incorrect indentation, fix the indent and skip over.
/// Returns true if handled (caller should continue to next cursor).
fn handle_skip_over_with_dedent(
    state: &mut EditorState,
    region: Option<&RegionLanguage>,
    events: &mut Vec<Event>,
    cursor_id: CursorId,
    ch: char,
    insert_position: usize,
    line_start: usize,
    tab_size: usize,
) -> bool {
    let correct_indent =
        calculate_closing_delimiter_indent(state, region, insert_position, ch, tab_size);
    let use_tabs = state.buffer_settings.use_tabs;

    // Calculate current visual indent width (tabs count as tab_size columns)
    let mut current_visual_indent = 0;
    let mut pos = line_start;
    while pos < insert_position {
        match state.buffer.slice_bytes(pos..pos + 1).first() {
            Some(&b' ') => current_visual_indent += 1,
            Some(&b'\t') => current_visual_indent += tab_size,
            _ => break,
        }
        pos += 1;
    }

    if current_visual_indent != correct_indent {
        // Delete incorrect spacing
        let deleted_text = state.get_edit_text(line_start, insert_position);
        events.push(Event::Delete {
            range: line_start..insert_position,
            deleted_text,
            cursor_id,
        });

        // Insert correct spacing using tabs or spaces per language config
        let indent_str = indent_to_string(correct_indent, use_tabs, tab_size);
        let indent_byte_len = indent_str.len();
        if indent_byte_len > 0 {
            events.push(Event::Insert {
                position: line_start,
                text: indent_str.into(),
                cursor_id,
            });
        }

        // Move cursor to after the closing delimiter
        events.push(Event::MoveCursor {
            cursor_id,
            old_position: line_start + indent_byte_len,
            new_position: line_start + indent_byte_len + 1,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });
        return true;
    }
    false
}

/// Handle simple skip-over: move cursor past existing closing bracket/quote.
fn handle_skip_over(events: &mut Vec<Event>, cursor_id: CursorId, insert_position: usize) {
    events.push(Event::MoveCursor {
        cursor_id,
        old_position: insert_position,
        new_position: insert_position + 1,
        old_anchor: None,
        new_anchor: None,
        old_sticky_column: None,
        new_sticky_column: None,
    });
}

/// Rebase explicit `MoveCursor`s onto edits *other* cursors make below them
/// in the same event list.
///
/// The multi-cursor applier (`apply_events_as_bulk_edit`) applies every
/// `Insert`/`Delete` against the pre-key buffer, then shifts a cursor's
/// `MoveCursor` for the other edits below it only when that cursor also
/// carries an `Insert` at its own position (the auto-close shape); any other
/// move is taken as already post-edit, as indent and the other bulk emitters
/// produce. Emitters whose moves ignore edits made elsewhere in the list
/// bring them into post-edit coordinates here, keeping that rule true:
///
/// * the skip-over moves of [`insert_char_events`], which own no edit (a
///   second cursor stopped one byte short of its `)`, #3166);
/// * the normal Enter / Shift+Tab moves of the cursors no edit rule handled
///   ([`apply_edit_rules`]).
///
/// `events[edits]` and `events[moves]` are both in pre-key coordinates. Each
/// move is keyed on `origin(cursor, old_position)` and shifted (target and
/// anchor) by the net length of *other* cursors' edits strictly below it. A
/// cursor's own edits are already folded into its move (the dedent skip-over
/// re-inserts its own indent; a selection is deleted where the move starts).
/// A move whose cursor has an `Insert` at its origin is left to the applier.
fn rebase_moves_onto_edits(
    events: &mut [Event],
    edits: Range<usize>,
    moves: impl IntoIterator<Item = usize>,
    origin: impl Fn(CursorId, usize) -> usize,
) {
    let edits: Vec<(CursorId, usize, isize)> = events[edits]
        .iter()
        .filter_map(|event| match event {
            Event::Insert {
                position,
                text,
                cursor_id,
            } => Some((*cursor_id, *position, text.len() as isize)),
            Event::Delete {
                range, cursor_id, ..
            } => Some((*cursor_id, range.start, -(range.len() as isize))),
            _ => None,
        })
        .collect();
    if edits.is_empty() {
        return;
    }
    for index in moves {
        let Event::MoveCursor {
            cursor_id,
            old_position,
            ..
        } = events[index]
        else {
            continue;
        };
        let origin = origin(cursor_id, old_position);
        let applier_shifts = events.iter().any(|e| {
            matches!(e, Event::Insert { position, cursor_id: c, .. }
                if *c == cursor_id && *position == origin)
        });
        if applier_shifts {
            continue;
        }
        let shift: isize = edits
            .iter()
            .filter(|(id, position, _)| *id != cursor_id && *position < origin)
            .map(|(_, _, delta)| delta)
            .sum();
        if let Event::MoveCursor {
            new_position,
            new_anchor,
            ..
        } = &mut events[index]
        {
            *new_position = new_position.saturating_add_signed(shift);
            *new_anchor = new_anchor.map(|a| a.saturating_add_signed(shift));
        }
    }
}

/// Whether the text before `insert_position` on the line starting at
/// `line_start` begins with indentation: the only lines a typed closing
/// delimiter or keyword re-indents.
fn starts_indented(state: &mut EditorState, line_start: usize, insert_position: usize) -> bool {
    insert_position > line_start
        && state
            .buffer
            .get_text_range_mut(line_start, 1)
            .is_ok_and(|b| matches!(b.first(), Some(b' ' | b'\t')))
}

/// Handle auto-dedent: when typing a closing delimiter on a line with only spaces,
/// fix the indentation and insert the delimiter.
fn handle_auto_dedent(
    state: &mut EditorState,
    region: Option<&RegionLanguage>,
    events: &mut Vec<Event>,
    cursor_id: CursorId,
    ch: char,
    insert_position: usize,
    line_start: usize,
    tab_size: usize,
) {
    let correct_indent =
        calculate_closing_delimiter_indent(state, region, insert_position, ch, tab_size);

    // Delete the incorrect spacing
    let spaces_to_delete = insert_position - line_start;
    if spaces_to_delete > 0 {
        let deleted_text = state.get_edit_text(line_start, insert_position);
        events.push(Event::Delete {
            range: line_start..insert_position,
            deleted_text,
            cursor_id,
        });
    }

    // Insert correct spacing + the closing delimiter
    // Use tabs or spaces per language config
    let use_tabs = state.buffer_settings.use_tabs;
    let mut text = indent_to_string(correct_indent, use_tabs, tab_size);
    text.push(ch);
    events.push(Event::Insert {
        position: line_start,
        text: text.into(),
        cursor_id,
    });
}

/// Electric keyword dedent (issue #2582): typing the character that turns the
/// line into exactly "leading whitespace + a `decrease_indent_pattern` trigger
/// token" (Python `else:`, Ruby `end`, a custom `CLOSE`, …) re-indents the line
/// one level shallower — the keyword analogue of the electric `}` handled by
/// [`handle_auto_dedent`].
///
/// Deliberately conservative, mirroring how VS Code's `decreaseIndentPattern`
/// re-indents while typing:
/// - fires only with the cursor at end of line;
/// - fires only at the keystroke where the trigger regex first consumes the
///   whole line content, so later keystrokes on the same line never re-fire
///   and a trigger appearing mid-line never fires at all;
/// - only ever dedents — a line the user already dedented at or below the
///   target is left alone;
/// - skipped when the previous non-blank line opens a block, so a block's
///   first body line (e.g. Python `case` right under `match x:`) is never
///   pulled out of the block it belongs to.
///
/// Returns `true` when it emitted events (the typed char included), so the
/// caller skips the normal insertion for this cursor.
#[allow(clippy::too_many_arguments)]
fn handle_keyword_dedent(
    state: &mut EditorState,
    region: Option<&RegionLanguage>,
    events: &mut Vec<Event>,
    cursor_id: CursorId,
    ch: char,
    insert_position: usize,
    line_start: usize,
    char_after: Option<u8>,
    tab_size: usize,
) -> bool {
    // A real trigger is leading whitespace plus a short token; capping the
    // examined prefix keeps this O(1) per keystroke on long lines.
    const MAX_PREFIX_BYTES: usize = 128;
    if insert_position - line_start > MAX_PREFIX_BYTES {
        return false;
    }
    // Cursor must be at end of line (VS Code re-evaluates only while typing
    // the leading token at end-of-line).
    if !matches!(char_after, None | Some(b'\n') | Some(b'\r')) {
        return false;
    }
    let Some(rules) = indent_rules_at(state, region) else {
        return false;
    };

    // Masked view of the line content before the cursor (comment/string bytes
    // blanked to spaces, same convention as the rules tier), and the current
    // visual indent while we're scanning.
    let prefix_bytes = state.buffer.slice_bytes(line_start..insert_position);
    let mut before = String::with_capacity(prefix_bytes.len() + 1);
    let mut current_indent = 0;
    let mut in_leading_ws = true;
    for (i, &b) in prefix_bytes.iter().enumerate() {
        if b == b'\r' {
            continue;
        }
        if in_leading_ws {
            match b {
                b' ' => current_indent += 1,
                b'\t' => current_indent += tab_size,
                _ => in_leading_ws = false,
            }
        }
        if byte_is_code(state, line_start + i) {
            before.push(b as char);
        } else {
            before.push(' ');
        }
    }

    // Fire exactly when this keystroke completes the trigger.
    let mut after = before.clone();
    after.push(ch);
    if !rules.decrease_consumes_line(&after) || rules.decrease_consumes_line(&before) {
        return false;
    }

    let Some(target_indent) =
        rules.on_type_dedent_target(&state.buffer, line_start, &after, tab_size, |b| {
            byte_is_code(state, b)
        })
    else {
        return false;
    };
    if target_indent >= current_indent {
        return false;
    }

    // Replace the whole prefix with re-indented content + the typed char in
    // one Delete + one Insert, mirroring `handle_auto_dedent` (single undo
    // step; cursor ends up after the typed char).
    let prefix = state.get_text_range(line_start, insert_position);
    events.push(Event::Delete {
        range: line_start..insert_position,
        deleted_text: prefix.clone().into(),
        cursor_id,
    });
    let use_tabs = state.buffer_settings.use_tabs;
    let mut text = indent_to_string(target_indent, use_tabs, tab_size);
    // Splitting after leading whitespace is char-boundary-safe: space/tab are
    // single-byte ASCII.
    text.push_str(prefix.trim_start_matches([' ', '\t']));
    text.push(ch);
    events.push(Event::Insert {
        position: line_start,
        text: text.into(),
        cursor_id,
    });
    true
}

/// Check if auto-close should happen based on character after cursor.
fn should_auto_close(char_after: Option<u8>) -> bool {
    let is_alphanumeric_after = char_after
        .map(|b| b.is_ascii_alphanumeric() || b == b'_')
        .unwrap_or(false);
    !is_alphanumeric_after
}

/// Handle auto-close: insert both opening and closing bracket/quote.
fn handle_auto_close(
    events: &mut Vec<Event>,
    cursor_id: CursorId,
    ch: char,
    close_char: char,
    insert_position: usize,
) {
    // Insert opening + closing character
    let text = format!("{}{}", ch, close_char);
    events.push(Event::Insert {
        position: insert_position,
        text: text.into(),
        cursor_id,
    });
    // Move cursor between the brackets
    events.push(Event::MoveCursor {
        cursor_id,
        old_position: insert_position + 2,
        new_position: insert_position + 1,
        old_anchor: None,
        new_anchor: None,
        old_sticky_column: None,
        new_sticky_column: None,
    });
}

/// Cursor context data collected before processing insertions.
struct InsertCursorData {
    cursor_id: CursorId,
    selection: Option<Range<usize>>,
    insert_position: usize,
    line_start: usize,
    only_spaces: bool,
    char_after: Option<u8>,
    deleted_text: Option<EditText>,
    /// Text that materializes the cursor's virtual-space position (line
    /// endings for virtual lines below the buffer end, then column padding).
    /// Empty unless the cursor is in virtual space. Typing inserts this
    /// before the typed character.
    virtual_gap: String,
}

/// Find the start of the line containing `pos`, and report whether everything
/// between it and `pos` is a space or a tab (the auto-dedent precondition).
///
/// Two questions, and they want different machinery.
///
/// *Where the line starts* is a question about structure, and the piece tree
/// already knows where its line feeds are — so it is asked, not read. Reading
/// backwards to find a newline costs the distance to it, which on a file that
/// is one long line is the whole file: measured at 18 MB in 4,417 block reads
/// for a single keystroke, the largest single cost of typing there.
///
/// *Whether the prefix is blank* is settled by the first non-blank byte to the
/// left of the cursor, so the scan stops there rather than continuing to the
/// line start. That is exact, and it costs the length of the run of blanks —
/// the indentation itself, which is what the question is about. On a minified
/// line the byte before the cursor already settles it.
fn line_start_and_blank_prefix(state: &mut EditorState, pos: usize) -> (usize, bool) {
    const CHUNK: usize = 4096;
    let buffer_len = state.buffer.len();
    let line_start = state
        .buffer
        .prev_line_start_within(pos, buffer_len)
        .unwrap_or(0);

    let mut end = pos;
    while end > line_start {
        let start = end.saturating_sub(CHUNK).max(line_start);
        let bytes = state.buffer.slice_bytes(start..end);
        if !bytes.iter().all(|&b| b == b' ' || b == b'\t') {
            return (line_start, false);
        }
        end = start;
    }
    (line_start, true)
}

/// Collect cursor data needed for character insertion.
fn collect_insert_cursor_data(state: &mut EditorState, cursors: &Cursors) -> Vec<InsertCursorData> {
    // Collect cursors and sort by the effective insert position (reverse order)
    let mut cursor_vec: Vec<_> = cursors.iter().collect();
    cursor_vec.sort_by_key(|(_, c)| {
        let insert_pos = c.selection_range().map(|r| r.start).unwrap_or(c.position);
        std::cmp::Reverse(insert_pos)
    });

    // Collect cursor IDs and positions
    let vs_mode = state.buffer_settings.virtual_space;
    let line_ending = state.buffer.line_ending().insertion_str();
    let cursor_info: Vec<_> = cursor_vec
        .iter()
        .map(|(cursor_id, cursor)| {
            let selection = cursor.selection_range();
            let insert_position = selection
                .as_ref()
                .map(|r| r.start)
                .unwrap_or(cursor.position);
            let virtual_gap = crate::model::virtual_space::virtual_gap_text(
                vs_mode,
                &state.buffer,
                cursor,
                line_ending,
            );
            (*cursor_id, selection, insert_position, virtual_gap)
        })
        .collect();

    drop(cursor_vec);

    // Collect all cursor data with buffer access
    cursor_info
        .into_iter()
        .map(|(cursor_id, selection, insert_position, virtual_gap)| {
            // Calculate line start for auto-dedent
            let (line_start, only_spaces) = line_start_and_blank_prefix(state, insert_position);

            let check_pos = selection.as_ref().map(|r| r.end).unwrap_or(insert_position);
            let char_after = if check_pos < state.buffer.len() {
                state
                    .buffer
                    .slice_bytes(check_pos..check_pos + 1)
                    .first()
                    .copied()
            } else {
                None
            };

            let deleted_text = selection
                .as_ref()
                .map(|r| state.get_edit_text(r.start, r.end));

            InsertCursorData {
                cursor_id,
                selection,
                insert_position,
                line_start,
                only_spaces,
                char_after,
                deleted_text,
                virtual_gap,
            }
        })
        .collect()
}

/// Handle InsertChar action - insert character at each cursor position.
///
/// With more than one cursor the resulting list is meaningful only to
/// `apply_events_as_bulk_edit`, which applies every edit against the
/// original buffer and shifts cursor targets itself: a skip-over's
/// `MoveCursor` is rebased onto the other cursors' edits before it leaves
/// here (see [`rebase_moves_onto_edits`]), while an auto-close's is left
/// pre-edit for that applier to shift. Feeding the same list to
/// `EditorState::apply` one event at a time would shift the skip-over
/// moves a second time. Every multi-cursor dispatcher already routes lists
/// of more than one event to the bulk applier; the single-cursor list has
/// no other cursors' edits and is unchanged.
#[allow(clippy::too_many_arguments)]
fn insert_char_events(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    ch: char,
    tab_size: usize,
    auto_indent: bool,
    auto_close: bool,
    auto_surround: bool,
    block_pads: &[(CursorId, usize)],
    language_lookup: Option<&LanguageLookup<'_>>,
) {
    let is_closing_delimiter = matches!(ch, '}' | ')' | ']');
    let auto_close_char = get_auto_close_char(ch, auto_close, &state.language);
    // Surrounding a selection is governed by `auto_surround` alone: a language
    // (or user) that turns auto-close off — Markdown, say — still gets
    // select-then-type-a-delimiter wrapping.
    let surround_char = get_auto_close_char(ch, auto_surround, &state.language);
    let cursor_data = collect_insert_cursor_data(state, cursors);
    // Indices into `events` of the `MoveCursor`s the skip-over paths emit;
    // they are rebased onto the other cursors' edits after the loop.
    let mut skip_over_moves: Vec<usize> = Vec::new();

    // A fenced code block re-indents a typed closer or keyword by its own
    // language. Only indented lines re-indent, so look the languages up
    // (once, for all cursors) only when some cursor's line is indented.
    let languages = if cursor_data
        .iter()
        .any(|d| starts_indented(state, d.line_start, d.insert_position))
    {
        cursor_languages(state, cursors, language_lookup)
    } else {
        CursorLanguages::default()
    };

    for data in cursor_data {
        let region = languages.get(data.cursor_id);
        let indent_here = region.map_or(auto_indent, |r| r.auto_indent);
        // Virtual space: materialize the gap between the buffer/line content
        // end and the cursor, then the typed character — as one Insert so a
        // single undo removes both. Auto-close/skip-over don't apply out in
        // virtual space; the cursor is past every existing delimiter. The
        // gap may come from the cursor itself (columns past EOL and/or lines
        // below the buffer end) or from a block-selection rectangle whose
        // left edge is past this line's end.
        let block_pad = block_pads
            .iter()
            .find(|(id, _)| *id == data.cursor_id)
            .map(|(_, pad)| *pad)
            .unwrap_or(0);
        let gap = if !data.virtual_gap.is_empty() {
            data.virtual_gap.clone()
        } else {
            " ".repeat(block_pad)
        };
        if !gap.is_empty() && data.selection.is_none() {
            events.push(Event::Insert {
                position: data.insert_position,
                text: format!("{}{}", gap, ch).into(),
                cursor_id: data.cursor_id,
            });
            continue;
        }

        // Surround selection: when text is selected and the typed character has a
        // matching close pair, wrap the selection instead of replacing it.
        if auto_surround {
            if let Some(close_char) = surround_char {
                if let (Some(range), Some(_)) = (&data.selection, &data.deleted_text) {
                    let sel_start = range.start;
                    let sel_end = range.end;
                    // Insert closing char at end of selection first (higher position)
                    events.push(Event::Insert {
                        position: sel_end,
                        text: close_char.to_string().into(),
                        cursor_id: data.cursor_id,
                    });
                    // Insert opening char at start of selection
                    events.push(Event::Insert {
                        position: sel_start,
                        text: ch.to_string().into(),
                        cursor_id: data.cursor_id,
                    });
                    // Place cursor after closing char (sel_end + 2: +1 for open, +1 for close)
                    events.push(Event::MoveCursor {
                        cursor_id: data.cursor_id,
                        old_position: sel_end + 2,
                        new_position: sel_end + 2,
                        old_anchor: None,
                        new_anchor: None,
                        old_sticky_column: None,
                        new_sticky_column: None,
                    });
                    continue;
                }
            }
        }

        // Delete selection if present
        let had_selection = data.selection.is_some();
        if let (Some(range), Some(text)) = (data.selection, data.deleted_text) {
            events.push(Event::Delete {
                range,
                deleted_text: text,
                cursor_id: data.cursor_id,
            });
        }

        // Try skip-over logic for closing brackets/quotes
        // Single quotes are excluded in markdown (apostrophes, not paired quotes)
        let skip_single_quote = ch == '\'' && matches!(state.language.as_str(), "markdown" | "mdx");
        if auto_close && matches!(ch, ')' | ']' | '}' | '"' | '\'' | '`') && !skip_single_quote {
            if let Some(next_byte) = data.char_after {
                if next_byte == ch as u8 {
                    // Try skip-over with dedent for closing delimiters
                    if is_closing_delimiter
                        && data.only_spaces
                        && data.insert_position > data.line_start
                        && handle_skip_over_with_dedent(
                            state,
                            region,
                            events,
                            data.cursor_id,
                            ch,
                            data.insert_position,
                            data.line_start,
                            tab_size,
                        )
                    {
                        skip_over_moves.push(events.len() - 1);
                        continue;
                    }
                    // Simple skip-over
                    handle_skip_over(events, data.cursor_id, data.insert_position);
                    skip_over_moves.push(events.len() - 1);
                    continue;
                }
            }
        }

        // Try auto-dedent for closing delimiters
        if is_closing_delimiter
            && indent_here
            && data.only_spaces
            && data.insert_position > data.line_start
        {
            handle_auto_dedent(
                state,
                region,
                events,
                data.cursor_id,
                ch,
                data.insert_position,
                data.line_start,
                tab_size,
            );
            continue;
        }

        // Electric keyword dedent (issue #2582): typing the char that
        // completes a dedent-trigger line (`else:`, `end`, custom `CLOSE`, …)
        // re-indents the line the same way `}` does above.
        if indent_here
            && !is_closing_delimiter
            && !had_selection
            && handle_keyword_dedent(
                state,
                region,
                events,
                data.cursor_id,
                ch,
                data.insert_position,
                data.line_start,
                data.char_after,
                tab_size,
            )
        {
            continue;
        }

        // Try auto-close
        // Suppress auto-close for quotes when cursor is inside a string
        if let Some(close_char) = auto_close_char {
            let suppress_quote_in_string = matches!(ch, '"' | '\'' | '`')
                && state.highlighter.category_at_position(data.insert_position)
                    == Some(HighlightCategory::String);
            if !suppress_quote_in_string && should_auto_close(data.char_after) {
                handle_auto_close(events, data.cursor_id, ch, close_char, data.insert_position);
                continue;
            }
        }

        // Normal character insertion
        events.push(Event::Insert {
            position: data.insert_position,
            text: ch.to_string().into(),
            cursor_id: data.cursor_id,
        });
    }

    let len = events.len();
    rebase_moves_onto_edits(events, 0..len, skip_over_moves, |_, old_position| {
        old_position
    });
}

/// Calculate the maximum valid cursor position in the buffer.
/// This is the end of the last line (excluding trailing newline).
/// For empty buffers, returns 0.
fn max_cursor_position(buffer: &Buffer) -> usize {
    // The maximum cursor position is simply the end of the buffer
    // No need to use line iterator or calculate line positions
    buffer.len()
}

/// Transform selected text (or current word if no selection) using the given transform function.
/// Processes cursors in reverse order to avoid position shifts.
fn transform_case<F>(
    state: &mut EditorState,
    cursors: &mut Cursors,
    events: &mut Vec<Event>,
    transform: F,
) where
    F: Fn(&str) -> String,
{
    let mut selections: Vec<_> = cursors
        .iter()
        .map(|(cursor_id, cursor)| {
            if let Some(range) = cursor.selection_range() {
                (cursor_id, range.start, range.end)
            } else {
                // No selection - use current word
                let word_start = find_word_start(&state.buffer, cursor.position);
                let word_end = find_word_end(&state.buffer, word_start);
                (cursor_id, word_start, word_end)
            }
        })
        .filter(|(_, start, end)| start < end)
        .collect();
    selections.sort_by_key(|(_, start, _)| std::cmp::Reverse(*start));

    for (cursor_id, start, end) in selections {
        let text = state.get_text_range(start, end);
        let transformed = transform(&text);
        if transformed != text {
            events.push(Event::Delete {
                range: start..end,
                deleted_text: text.into(),
                cursor_id,
            });
            events.push(Event::Insert {
                position: start,
                text: transformed.into(),
                cursor_id,
            });
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn handle_insert_newline(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    tab_size: usize,
    auto_indent: bool,
    auto_close: bool,
    _estimated_line_length: usize,
    languages: &CursorLanguages,
) {
    // Sort cursors by position (reverse order) to avoid position shifts
    let mut cursor_vec: Vec<_> = cursors.iter().collect();
    cursor_vec.sort_by_key(|(_, c)| std::cmp::Reverse(c.position));

    // Collect deletions and positions for indentation
    let deletions: Vec<_> = cursor_vec
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            cursor
                .selection_range()
                .map(|range| (*cursor_id, range.clone(), range.start))
        })
        .collect();

    let indent_positions: Vec<_> = cursor_vec
        .iter()
        .map(|(cursor_id, cursor)| {
            let indent_position = cursor
                .selection_range()
                .map(|r| r.start)
                .unwrap_or(cursor.position);
            (*cursor_id, indent_position)
        })
        .collect();

    // Get text for deletions and build delete events
    for (cursor_id, range, _start) in deletions {
        let deleted_text = state.get_edit_text(range.start, range.end);
        events.push(Event::Delete {
            range,
            deleted_text,
            cursor_id,
        });
    }

    // Now process insertions
    let line_ending = state.buffer.line_ending().insertion_str();
    for (cursor_id, indent_position) in indent_positions {
        // Calculate indent for new line
        let mut text = line_ending.to_string();

        // Check for bracket expansion: cursor between matching brackets like {|}
        // Only applies to braces, brackets, and parentheses (not quotes)
        let bracket_expansion = if auto_close && indent_position > 0 {
            let char_before = state
                .buffer
                .slice_bytes(indent_position.saturating_sub(1)..indent_position)
                .first()
                .copied();
            let char_after = if indent_position < state.buffer.len() {
                state
                    .buffer
                    .slice_bytes(indent_position..indent_position + 1)
                    .first()
                    .copied()
            } else {
                None
            };

            // Check if we're between matching brackets (not quotes)
            matches!(
                (char_before, char_after),
                (Some(b'('), Some(b')')) | (Some(b'['), Some(b']')) | (Some(b'{'), Some(b'}'))
            )
        } else {
            false
        };
        // Further inside a list opened earlier on this line (`foo(a,│)`,
        // #3798): expanded the same way, when the indenter agrees the line
        // opened a group (it indents the new line past the opener's line).
        let split_pair = auto_close
            && !bracket_expansion
            && splits_list_pair(
                state,
                indent_position,
                state
                    .buffer
                    .slice_bytes(indent_position..(indent_position + 1).min(state.buffer.len()))
                    .first()
                    .copied(),
            );

        // Track cursor line position for bracket expansion
        // After bracket expansion, cursor should be at end of cursor line, not at end of closing bracket line
        let mut cursor_line_end_position: Option<usize> = None;

        // In an embedded region (a fenced code block), its language decides.
        let region = languages.get(cursor_id);
        let auto_indent = region.map_or(auto_indent, |r| r.auto_indent);

        if auto_indent {
            let use_tabs = state.buffer_settings.use_tabs;
            // Tiering: a language with a *bundled* tree-sitter grammar (Go,
            // JSON(C), TypeScript, JavaScript, Templ) uses the AST indenter,
            // which handles its block structure — and strings/comments —
            // precisely. Every other language uses the per-language regex rules
            // tier (keyed by syntax name, with comment/string scope masking),
            // falling back to the language-agnostic heuristic for unknown
            // syntaxes (.txt, …). `IndentCalculator` itself also falls back to
            // the rules tier when a language has no grammar. A cursor in an
            // embedded region skips the tree-sitter tier, which parses the
            // whole buffer as one language, and indents by the region's rules.
            let indent_width_opt = match (region, state.highlighter.language()) {
                (Some(region), _) => Some(non_grammar_indent(
                    state,
                    indent_position,
                    tab_size,
                    region.language.as_deref(),
                    region.syntax.as_deref(),
                )),
                (None, Some(language)) if language.ts_language().is_some() => state
                    .indent_calculator
                    .borrow_mut()
                    .calculate_indent(&state.buffer, indent_position, language, tab_size),
                _ => Some(non_grammar_indent(
                    state,
                    indent_position,
                    tab_size,
                    Some(&state.language),
                    state.highlighter.syntax_name(),
                )),
            };
            if let Some(indent_width) = indent_width_opt {
                let indent_str = indent_to_string(indent_width, use_tabs, tab_size);
                text.push_str(&indent_str);

                let opening_bracket_indent =
                    crate::primitives::indent::IndentCalculator::get_line_indent_at_position(
                        &state.buffer,
                        indent_position.saturating_sub(1),
                        tab_size,
                    );
                if bracket_expansion || (split_pair && indent_width > opening_bracket_indent) {
                    cursor_line_end_position =
                        Some(indent_position + line_ending.len() + indent_str.len());
                    text.push_str(line_ending);
                    text.push_str(&indent_to_string(
                        opening_bracket_indent,
                        use_tabs,
                        tab_size,
                    ));
                }
            }
        }

        // Calculate where cursor will end up after insert
        let cursor_after_insert = indent_position + text.len();

        events.push(Event::Insert {
            position: indent_position,
            text: text.into(),
            cursor_id,
        });

        // For bracket expansion, move cursor back to the cursor line
        // (not the closing bracket line where it ends up after insert)
        if let Some(cursor_line_end) = cursor_line_end_position {
            // Get current cursor state to build the MoveCursor event
            if let Some(cursor) = cursors.get(cursor_id) {
                events.push(Event::MoveCursor {
                    cursor_id,
                    old_position: cursor_after_insert,
                    new_position: cursor_line_end,
                    old_anchor: None, // No selection after bracket expansion
                    new_anchor: None,
                    old_sticky_column: cursor.sticky_column,
                    // No explicit goal column: `cursor_line_end` is a byte
                    // *position*, not a column — using it as a sticky column
                    // sent later vertical moves to a far-right column.
                    new_sticky_column: None,
                });
            }
        }
    }
}

fn handle_dedent_selection(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    tab_size: usize,
    estimated_line_length: usize,
) {
    // Dedent selected lines and preserve selections
    // Collect all line starts from all cursors first to avoid position shifts
    use std::collections::BTreeMap;
    let mut all_line_deletions: BTreeMap<usize, (usize, String)> = BTreeMap::new();
    let mut cursor_info = Vec::new();

    for (cursor_id, cursor) in cursors.iter() {
        let has_selection = cursor.selection_range().is_some();

        let (start_pos, end_pos) = if let Some(range) = cursor.selection_range() {
            (range.start, range.end)
        } else {
            // No selection - dedent current line
            let iter = state
                .buffer
                .line_iterator(cursor.position, estimated_line_length);
            let line_start = iter.current_position();
            (line_start, cursor.position)
        };

        // Find all line starts in the range using helper function
        let line_starts =
            collect_line_starts(&mut state.buffer, start_pos, end_pos, estimated_line_length);

        // For each line start, calculate what to delete
        for &line_start in &line_starts {
            if let std::collections::btree_map::Entry::Vacant(e) =
                all_line_deletions.entry(line_start)
            {
                let (chars_to_remove, deleted_text) =
                    calculate_leading_whitespace_removal(&state.buffer, line_start, tab_size);

                if chars_to_remove > 0 {
                    e.insert((chars_to_remove, deleted_text));
                }
            }
        }

        // Store cursor info for later restoration
        cursor_info.push((
            cursor_id,
            cursor.position,
            cursor.anchor,
            cursor.sticky_column,
            has_selection,
            start_pos,
            end_pos,
        ));
    }

    // Create delete events in reverse order to avoid position shifts
    let first_cursor_id = cursors.iter().next().unwrap().0;
    for (&line_start, (chars_to_remove, deleted_text)) in all_line_deletions.iter().rev() {
        events.push(Event::Delete {
            range: line_start..line_start + chars_to_remove,
            deleted_text: deleted_text.clone().into(),
            cursor_id: first_cursor_id,
        });
    }

    // Calculate new cursor/selection positions and add MoveCursor events
    for (
        cursor_id,
        old_position,
        old_anchor,
        old_sticky_column,
        has_selection,
        start_pos,
        end_pos,
    ) in cursor_info
    {
        // Calculate how many chars were removed before start_pos and end_pos
        let mut removed_before_start = 0;
        let mut removed_before_end = 0;
        let mut removed_before_position = 0;

        for (&line_start, &(chars_to_remove, _)) in &all_line_deletions {
            if line_start < start_pos {
                removed_before_start += chars_to_remove;
            }
            if line_start <= end_pos {
                removed_before_end += chars_to_remove;
            }
            if line_start < old_position {
                removed_before_position += chars_to_remove;
            }
        }

        if has_selection {
            // Had selection - restore it with adjusted positions
            let new_anchor = start_pos.saturating_sub(removed_before_start);
            let new_position = end_pos.saturating_sub(removed_before_end);
            add_move_cursor_event(
                events,
                cursor_id,
                old_position,
                new_position,
                old_anchor,
                Some(new_anchor),
                old_sticky_column,
            );
        } else {
            // No selection - just move cursor back by amount removed before it
            let new_position = old_position.saturating_sub(removed_before_position);
            add_move_cursor_event(
                events,
                cursor_id,
                old_position,
                new_position,
                old_anchor,
                None,
                old_sticky_column,
            );
        }
    }
}

fn handle_insert_tab(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    tab_size: usize,
    estimated_line_length: usize,
) {
    // Insert a tab character or spaces based on language config
    let tab_str = indent_unit(state.buffer_settings.use_tabs, tab_size);

    // Check if any cursor has a selection
    let has_selection = cursors
        .iter()
        .any(|(_, cursor)| cursor.selection_range().is_some());

    if has_selection {
        // Indent selected lines and preserve selections
        // Collect all line starts from all cursors first to avoid position shifts
        use std::collections::BTreeSet;
        let mut all_line_starts = BTreeSet::new();
        let mut cursor_info = Vec::new();

        for (cursor_id, cursor) in cursors.iter() {
            if let Some(range) = cursor.selection_range() {
                let (start_pos, end_pos) = (range.start, range.end);

                // Find all line starts in the range using helper function
                let line_starts = collect_line_starts(
                    &mut state.buffer,
                    start_pos,
                    end_pos,
                    estimated_line_length,
                );

                // Add to global set (automatically deduplicates and sorts)
                all_line_starts.extend(line_starts.iter());

                // Store cursor info for later restoration
                cursor_info.push((
                    cursor_id,
                    cursor.position,
                    cursor.anchor,
                    cursor.sticky_column,
                    start_pos,
                    end_pos,
                ));
            }
        }

        // Create insert events for all line starts in reverse order
        // This ensures later positions aren't shifted by earlier insertions
        let first_cursor_id = cursors.iter().next().unwrap().0;
        for &line_start in all_line_starts.iter().rev() {
            events.push(Event::Insert {
                position: line_start,
                text: tab_str.clone().into(),
                cursor_id: first_cursor_id,
            });
        }

        // Calculate new selection positions and add MoveCursor events
        let indent_len = tab_str.len();
        for (cursor_id, old_position, old_anchor, old_sticky_column, start_pos, end_pos) in
            cursor_info
        {
            // Count how many indents were inserted at or before each position
            // Use <= for anchor because we insert at line starts, and positions >= line_start shift
            // Use < for position to avoid double-counting the indent at position itself
            let indents_at_or_before_anchor = all_line_starts
                .iter()
                .filter(|&&pos| pos <= start_pos)
                .count();
            let indents_before_position =
                all_line_starts.iter().filter(|&&pos| pos < end_pos).count();

            let new_anchor = start_pos + (indents_at_or_before_anchor * indent_len);
            let new_position = end_pos + (indents_before_position * indent_len);

            add_move_cursor_event(
                events,
                cursor_id,
                old_position,
                new_position,
                old_anchor,
                Some(new_anchor),
                old_sticky_column,
            );
        }
    } else {
        // No selection - insert tab character at cursor position
        // Sort cursors by position (reverse order) to avoid position shifts
        let mut cursor_vec: Vec<_> = cursors.iter().collect();
        cursor_vec.sort_by_key(|(_, c)| std::cmp::Reverse(c.position));

        // Insert tabs (materializing any virtual-space gap first)
        let vs_mode = state.buffer_settings.virtual_space;
        let line_ending = state.buffer.line_ending().insertion_str();
        for (cursor_id, cursor) in cursor_vec {
            let gap = crate::model::virtual_space::virtual_gap_text(
                vs_mode,
                &state.buffer,
                cursor,
                line_ending,
            );
            let text = if gap.is_empty() {
                tab_str.clone()
            } else {
                format!("{}{}", gap, tab_str)
            };
            events.push(Event::Insert {
                position: cursor.position,
                text: text.into(),
                cursor_id,
            });
        }
    }
}

/// Move or extend selection up by one line, using visual columns for wide-character accuracy.
///
/// When `extend_selection` is false (MoveUp): collapses any selection to the top edge first
/// (VSCode/Sublime behavior, issue #1566), then respects Emacs mark mode via deselect_on_move.
/// When `extend_selection` is true (SelectUp): keeps the existing anchor fixed and extends it.
///
/// With nothing above to move to, an extending move still takes the head to the start of the
/// buffer (issue #3006) and a plain one leaves the cursor where it is — but either way the
/// selection goes, because the anchor comes from [`vertical_move_anchor`] outside the
/// branches. Deciding it inside the branch that found somewhere to move is what left Up dead
/// on a selection starting at the first line (issue #3486).
fn handle_vertical_up(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
    extend_selection: bool,
    clamp_to_last_char: bool,
) {
    let vs_mode = state.buffer_settings.virtual_space;
    for (cursor_id, cursor) in cursors.iter() {
        // On a virtual line below the buffer end, Up steps back through the
        // virtual lines before any real line movement.
        let vlines = cursor_virtual_lines(vs_mode, &state.buffer, cursor);
        if vlines > 0 && !extend_selection {
            state.pending_virtual_lines.push((cursor_id, vlines - 1));
            events.push(Event::MoveCursor {
                cursor_id,
                old_position: cursor.position,
                new_position: cursor.position,
                old_anchor: cursor.anchor,
                new_anchor: None,
                old_sticky_column: cursor.sticky_column,
                new_sticky_column: cursor.sticky_column,
            });
            continue;
        }

        let from_pos = if !extend_selection && cursor.deselect_on_move {
            cursor
                .selection_range()
                .map(|r| r.start)
                .unwrap_or(cursor.position)
        } else {
            cursor.position
        };

        let (current_visual_column, _) =
            calculate_visual_column(&mut state.buffer, from_pos, estimated_line_length);
        let goal_visual_column = cursor.sticky_column.unwrap_or(current_visual_column);

        let new_anchor = vertical_move_anchor(
            cursor.position,
            cursor.anchor,
            cursor.deselect_on_move,
            extend_selection,
        );
        let new_pos = match previous_logical_line(&mut state.buffer, from_pos, goal_visual_column) {
            LineAbove::Found(prev_line_start, prev_line_content) => {
                let prev_line_text = prev_line_content.trim_end_matches('\n');
                let byte_offset = byte_offset_at_visual_column(prev_line_text, goal_visual_column);
                let landed = prev_line_start + byte_offset;
                if clamp_to_last_char {
                    clamp_to_last_char_on_line(prev_line_start, &prev_line_content, landed)
                } else {
                    landed
                }
            }
            // The cursor is on the first line, so Up goes as far up as there
            // is: the start of the buffer (VSCode/Sublime, issue #3006 for an
            // extending move, and the same answer for a plain one — an arrow
            // that cannot take a whole line still takes the caret to the line
            // start rather than doing nothing at all).
            //
            // Only when the buffer really does start above the cursor. A line
            // that merely begins further back than the search reaches is not
            // the first line, and going to byte 0 on the strength of that
            // would swallow the file — `OutOfReach` stays put below.
            //
            // Already at byte 0 with nothing selected there is neither a move
            // nor an anchor to drop, so that falls through too and emits
            // nothing, leaving the sticky column alone.
            LineAbove::TopOfBuffer if cursor.position > 0 || cursor.anchor.is_some() => 0,
            LineAbove::TopOfBuffer | LineAbove::OutOfReach => from_pos,
        };

        // One event, emitted unless it would say nothing: a non-extending move
        // clears the selection whether or not the cursor had anywhere to go,
        // which is what Up and Down failed to do at the buffer's edges
        // (issue #3486). Saying nothing leaves the sticky column and the
        // anchor untouched, which is what an extending move already at the
        // buffer start wants.
        if new_pos != cursor.position || new_anchor != cursor.anchor {
            events.push(Event::MoveCursor {
                cursor_id,
                old_position: cursor.position,
                new_position: new_pos,
                old_anchor: cursor.anchor,
                new_anchor,
                old_sticky_column: cursor.sticky_column,
                new_sticky_column: Some(goal_visual_column),
            });
        }
    }
}

/// What a vertical move leaves behind as the anchor.
///
/// Stated once because three movers perform one — [`handle_vertical_up`],
/// [`handle_vertical_down`] and the cached-layout mover in `action_events.rs`
/// — and the rule does not depend on whether the cursor found anywhere to go.
/// Each of them used to fold it into the branch that computed the new
/// position, so a cursor with nowhere to move kept its selection and the key
/// read as dead (issue #3486). Keeping it out here is what stops the next
/// mover from forgetting it.
pub(crate) fn vertical_move_anchor(
    position: usize,
    anchor: Option<usize>,
    deselect_on_move: bool,
    extend_selection: bool,
) -> Option<usize> {
    if extend_selection {
        Some(anchor.unwrap_or(position))
    } else if deselect_on_move {
        None
    } else {
        anchor
    }
}

/// Move or extend selection down by one line, using visual columns for wide-character accuracy.
///
/// The mirror of [`handle_vertical_up`], including its boundary rule: on the last line the move
/// takes the cursor to the buffer's end rather than nowhere, and the anchor is decided outside
/// the branches either way. Virtual space is the one case where the position deliberately does
/// not change and an event still goes out.
fn handle_vertical_down(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
    extend_selection: bool,
    clamp_to_last_char: bool,
) {
    let vs_mode = state.buffer_settings.virtual_space;
    for (cursor_id, cursor) in cursors.iter() {
        let from_pos = if !extend_selection && cursor.deselect_on_move {
            cursor
                .selection_range()
                .map(|r| r.end)
                .unwrap_or(cursor.position)
        } else {
            cursor.position
        };

        let (current_visual_column, _) =
            calculate_visual_column(&mut state.buffer, from_pos, estimated_line_length);
        let goal_visual_column = cursor.sticky_column.unwrap_or(current_visual_column);

        // The next *logical* line, found by scanning for the line break rather
        // than by reading the line. `next_line` yields an over-long line in
        // `MAX_LINE_BYTES` pieces, so asking it for "the next line" on a file
        // that is one enormous line hands back the next read *piece* of the
        // line the cursor is already on, and the cursor jumps 100 KB down a
        // line it never left (issue #1806). A line break or nothing.
        let next = next_logical_line(&mut state.buffer, from_pos, goal_visual_column);

        let new_anchor = vertical_move_anchor(
            cursor.position,
            cursor.anchor,
            cursor.deselect_on_move,
            extend_selection,
        );
        // Floating below the buffer's end is a move of its own: the byte
        // position parks at the end while the virtual line count grows, so the
        // event has to go out even though the position does not change.
        let mut floated = false;
        let new_pos = if clamp_to_last_char
            && next
                .as_ref()
                .is_none_or(|(start, content)| *start >= state.buffer.len() && content.is_empty())
        {
            // Vi `j` on the last line fails and leaves the caret where it is.
            // The empty line after a final newline is not a line in Vim's
            // model, so `j` does not move onto it either.
            from_pos
        } else if let Some((next_line_start, next_line_content)) = next {
            let next_line_text = next_line_content.trim_end_matches('\n');
            let byte_offset = byte_offset_at_visual_column(next_line_text, goal_visual_column);
            let landed = next_line_start + byte_offset;
            if clamp_to_last_char {
                clamp_to_last_char_on_line(next_line_start, &next_line_content, landed)
            } else {
                landed
            }
        } else if !extend_selection && cursor.anchor.is_none() && vs_mode.cursor_beyond_eol() {
            // Virtual space: float one line deeper below the buffer's end,
            // keeping the goal column. The byte position parks at the end; the
            // line count is installed when the event applies (see
            // pending_virtual_lines). This comes before the plain boundary
            // answer below, which would otherwise swallow the float.
            let vlines = cursor_virtual_lines(vs_mode, &state.buffer, cursor);
            state.pending_virtual_lines.push((cursor_id, vlines + 1));
            floated = true;
            state.buffer.len()
        } else if cursor.position < state.buffer.len() || cursor.anchor.is_some() {
            // The cursor is on the last line, so Down goes as far down as
            // there is: the end of the buffer. The mirror of the first-line
            // answer in `handle_vertical_up`, for an extending move (issue
            // #3006) and a plain one alike.
            state.buffer.len()
        } else {
            // Already at the end with nothing selected: no move and no anchor
            // to drop, so nothing is emitted and the sticky column survives.
            from_pos
        };

        // See the mirror of this in `handle_vertical_up`.
        if floated || new_pos != cursor.position || new_anchor != cursor.anchor {
            events.push(Event::MoveCursor {
                cursor_id,
                old_position: cursor.position,
                new_position: new_pos,
                old_anchor: cursor.anchor,
                new_anchor,
                old_sticky_column: cursor.sticky_column,
                new_sticky_column: Some(goal_visual_column),
            });
        }
    }
}

/// Scroll up by one page, moving or extending the selection.
///
/// See [`handle_vertical_up`] for the `extend_selection` contract.
fn handle_page_up(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    viewport_height: u16,
    estimated_line_length: usize,
    extend_selection: bool,
) {
    for (cursor_id, cursor) in cursors.iter() {
        let lines_to_move = viewport_height.saturating_sub(1) as usize;
        let (current_visual_column, _) =
            calculate_visual_column(&mut state.buffer, cursor.position, estimated_line_length);
        let goal_column = cursor.sticky_column.unwrap_or(current_visual_column);

        // The mirror of `handle_page_down`, and bounded for the same reason:
        // walking back through the reader's pieces measured a page in read
        // budgets rather than in lines.
        let mut line_start = logical_line_start(&mut state.buffer, cursor.position);
        let mut landed = None;
        let mut ran_out = false;
        for _ in 0..lines_to_move {
            if line_start == 0 {
                ran_out = true;
                break;
            }
            match state
                .buffer
                .prev_line_start_within(line_start - 1, VERTICAL_MOVE_SCAN_BYTES)
            {
                Some(prev) => {
                    line_start = prev;
                    landed = Some(prev);
                }
                None => {
                    ran_out = true;
                    break;
                }
            }
        }
        let new_pos = match (landed, ran_out) {
            // Fewer lines above than a page: the first page starts at the top.
            (Some(_), true) => 0,
            (Some(start), false) => {
                let text = line_text_for_column(&mut state.buffer, start, goal_column);
                start + byte_offset_at_visual_column(text.trim_end_matches('\n'), goal_column)
            }
            (None, _) => cursor.position,
        };

        let new_anchor = if extend_selection {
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
            new_sticky_column: Some(goal_column),
        });
    }
}

/// Scroll down by one page, moving or extending the selection.
///
/// See [`handle_vertical_up`] for the `extend_selection` contract.
fn handle_page_down(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    viewport_height: u16,
    estimated_line_length: usize,
    extend_selection: bool,
) {
    for (cursor_id, cursor) in cursors.iter() {
        let lines_to_move = viewport_height.saturating_sub(1) as usize;
        let (current_visual_column, _) =
            calculate_visual_column(&mut state.buffer, cursor.position, estimated_line_length);
        let goal_column = cursor.sticky_column.unwrap_or(current_visual_column);

        // Logical lines, not the reader's pieces. Asking the reader for "the
        // next line" hands back the next hundred-kilobyte piece of the line the
        // cursor is already on, so a page down a file that is one long line
        // walked thirty-nine pieces along it — a distance with no relation to
        // anything on screen.
        let mut line_start = cursor.position;
        let mut landed = None;
        let mut ran_out = false;
        for _ in 0..lines_to_move {
            match state
                .buffer
                .next_line_start_within(line_start, VERTICAL_MOVE_SCAN_BYTES)
            {
                Some(next) => {
                    line_start = next;
                    landed = Some(next);
                }
                None => {
                    ran_out = true;
                    break;
                }
            }
        }
        let new_pos = match (landed, ran_out) {
            // Fewer lines below than a page: the last page ends at the
            // buffer's end, which is where paging down the final screen has
            // always landed.
            (Some(_), true) => max_cursor_position(&state.buffer),
            (Some(start), false) => {
                let text = line_text_for_column(&mut state.buffer, start, goal_column);
                start + byte_offset_at_visual_column(text.trim_end_matches('\n'), goal_column)
            }
            // No line below at all. On a file that is one enormous line that is
            // the truth, and the cursor stays where it is — the same answer
            // `Down` gives.
            (None, _) => cursor.position,
        };

        let new_anchor = if extend_selection {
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
            new_sticky_column: Some(goal_column),
        });
    }
}

/// Delete using a cursor-relative boundary computed by `compute_range`.
///
/// If the cursor has an active selection, deletes that instead.  Used to
/// consolidate the identical boilerplate across DeleteWord* variants.
fn delete_by_boundary(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    compute_range: impl Fn(&Buffer, &Cursor) -> Option<Range<usize>>,
) {
    let deletions: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            cursor
                .selection_range()
                .or_else(|| compute_range(&state.buffer, cursor))
                .map(|range| (cursor_id, range))
        })
        .collect();
    apply_deletions(state, deletions, events);
}

fn handle_delete_backward(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    tab_size: usize,
    auto_close: bool,
    estimated_line_length: usize,
) {
    // Sort cursors by position (reverse order) to avoid position shifts
    let mut cursor_vec: Vec<_> = cursors.iter().collect();
    cursor_vec.sort_by_key(|(_, c)| std::cmp::Reverse(c.position));

    let vs_mode = state.buffer_settings.virtual_space;

    // Collect all deletions first, checking for smart dedent and auto-pair deletion
    let deletions: Vec<_> = cursor_vec
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            // Backspace in virtual space steps the cursor one column left
            // without touching the buffer (there is nothing to delete yet).
            // On a virtual line below the buffer end it stops at column 0
            // rather than eating the last real line's characters.
            if cursor_virtual_lines(vs_mode, &state.buffer, cursor) > 0 {
                let col = cursor.sticky_column.unwrap_or(0);
                if col > 0 {
                    events.push(Event::MoveCursor {
                        cursor_id: *cursor_id,
                        old_position: cursor.position,
                        new_position: cursor.position,
                        old_anchor: cursor.anchor,
                        new_anchor: None,
                        old_sticky_column: cursor.sticky_column,
                        new_sticky_column: Some(col - 1),
                    });
                }
                return None;
            }
            if cursor_virtual_columns(vs_mode, &state.buffer, cursor) > 0 {
                events.push(Event::MoveCursor {
                    cursor_id: *cursor_id,
                    old_position: cursor.position,
                    new_position: cursor.position,
                    old_anchor: cursor.anchor,
                    new_anchor: None,
                    old_sticky_column: cursor.sticky_column,
                    new_sticky_column: cursor.sticky_column.map(|s| s - 1),
                });
                return None;
            }
            if let Some(range) = cursor.selection_range() {
                Some((*cursor_id, range))
            } else if cursor.position > 0 {
                // Smart backspace: if cursor is after only whitespace indentation,
                // dedent by one indent unit instead of deleting a single character.
                // Deletes from just before the cursor (not from line start) so the
                // cursor naturally ends up at the right position.
                let iter = state
                    .buffer
                    .line_iterator(cursor.position, estimated_line_length);
                let line_start = iter.current_position();
                let prefix_len = cursor.position - line_start;

                if prefix_len > 0 {
                    let prefix_bytes = state.buffer.slice_bytes(line_start..cursor.position);
                    let all_whitespace = prefix_bytes.iter().all(|&b| b == b' ' || b == b'\t');

                    if all_whitespace && !prefix_bytes.is_empty() {
                        let last_byte = *prefix_bytes.last().unwrap();
                        let chars_to_remove = if last_byte == b'\t' {
                            1
                        } else {
                            // Count trailing spaces and remove up to tab_size
                            let trailing_spaces = prefix_bytes
                                .iter()
                                .rev()
                                .take_while(|&&b| b == b' ')
                                .count();
                            trailing_spaces.min(tab_size)
                        };
                        if chars_to_remove > 0 {
                            return Some((
                                *cursor_id,
                                cursor.position - chars_to_remove..cursor.position,
                            ));
                        }
                    }
                }

                // Normal backspace: delete one character
                // Use prev_char_boundary to delete one code point at a time
                // This allows "layer-by-layer" deletion of Thai combining marks
                // In CRLF files, this also ensures we delete \r\n as a unit
                let delete_from = state.buffer.prev_char_boundary(cursor.position);
                let delete_from = adjust_position_for_crlf_left(&state.buffer, delete_from);

                // Check for auto-pair deletion when auto_close is enabled
                // Note: Auto-pairs are ASCII-only, so we can safely check single bytes
                if auto_close && cursor.position < state.buffer.len() {
                    let char_before = state
                        .buffer
                        .slice_bytes(delete_from..cursor.position)
                        .first()
                        .copied();
                    let char_after = state
                        .buffer
                        .slice_bytes(cursor.position..cursor.position + 1)
                        .first()
                        .copied();

                    // Check if we're between matching brackets/quotes
                    let is_matching_pair = matches!(
                        (char_before, char_after),
                        (Some(b'('), Some(b')'))
                            | (Some(b'['), Some(b']'))
                            | (Some(b'{'), Some(b'}'))
                            | (Some(b'"'), Some(b'"'))
                            | (Some(b'\''), Some(b'\''))
                            | (Some(b'`'), Some(b'`'))
                    );

                    if is_matching_pair {
                        // Delete both opening and closing characters
                        Some((*cursor_id, delete_from..cursor.position + 1))
                    } else {
                        Some((*cursor_id, delete_from..cursor.position))
                    }
                } else {
                    Some((*cursor_id, delete_from..cursor.position))
                }
            } else {
                None
            }
        })
        .collect();

    // Get text and create delete events
    apply_deletions(state, deletions, events);
}

/// `Action::DeleteForward` — delete the selection, or the grapheme to the
/// right of each cursor when there is none.
fn handle_delete_forward(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    // Sort cursors by position (reverse order) to avoid position shifts
    let mut cursor_vec: Vec<_> = cursors.iter().collect();
    cursor_vec.sort_by_key(|(_, c)| std::cmp::Reverse(c.position));

    let buffer_len = state.buffer.len();

    let deletions: Vec<_> = cursor_vec
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            if let Some(range) = cursor.selection_range() {
                Some((*cursor_id, range))
            } else if cursor.position < buffer_len {
                // Use next_position_for_crlf to properly handle multi-byte UTF-8
                // characters; in CRLF files this deletes \r\n as a unit.
                let delete_to = next_position_for_crlf(&state.buffer, cursor.position, buffer_len);
                Some((*cursor_id, cursor.position..delete_to))
            } else {
                None
            }
        })
        .collect();

    apply_deletions(state, deletions, events);
}

/// `Action::DeleteLine` — delete the whole line (including its newline)
/// under each cursor.
fn handle_delete_line(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
) {
    let deletions: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            let mut iter = state
                .buffer
                .line_iterator(cursor.position, estimated_line_length);
            let line_start = iter.current_position();
            iter.next_line().map(|(_start, content)| {
                let line_end = line_start + content.len();
                (cursor_id, line_start..line_end)
            })
        })
        .collect();

    apply_deletions(state, deletions, events);
}

/// `Action::DeleteToLineEnd` — delete from each cursor to the end of its
/// line (Ctrl+K). When the cursor already sits at the line content end,
/// delete the trailing newline instead.
fn handle_delete_to_line_end(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
) {
    let deletions: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            let mut iter = state
                .buffer
                .line_iterator(cursor.position, estimated_line_length);
            let line_start = iter.current_position();
            iter.next_line().map(|(_start, content)| {
                let line_end = line_start + content_len_without_line_ending(&content);
                if cursor.position < line_end {
                    Some((cursor_id, cursor.position..line_end))
                } else {
                    // Cursor is at the end of the line content: delete the newline.
                    let full_line_end = line_start + content.len();
                    if cursor.position < full_line_end {
                        Some((cursor_id, cursor.position..full_line_end))
                    } else {
                        None
                    }
                }
            })?
        })
        .collect();

    apply_deletions(state, deletions, events);
}

/// `Action::DeleteToLineStart` — delete from the start of each cursor's
/// line up to the cursor (Ctrl+U).
fn handle_delete_to_line_start(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
) {
    let deletions: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            let iter = state
                .buffer
                .line_iterator(cursor.position, estimated_line_length);
            let line_start = iter.current_position();
            (cursor.position > line_start).then_some((cursor_id, line_start..cursor.position))
        })
        .collect();

    apply_deletions(state, deletions, events);
}

/// `Action::TransposeChars` — swap the character before each cursor with the
/// one at it (Emacs C-t).
fn handle_transpose_chars(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    // Collect cursor positions first to avoid borrow issues.
    let cursor_positions: Vec<_> = cursors.iter().map(|(id, c)| (id, c.position)).collect();

    for (cursor_id, pos) in cursor_positions {
        // Need at least 2 characters: one before and one at the cursor.
        if pos > 0 && pos < state.buffer.len() {
            let text = state.get_text_range(pos - 1, pos + 1);
            let chars: Vec<char> = text.chars().collect();
            if chars.len() >= 2 {
                events.push(Event::Delete {
                    range: (pos - 1)..(pos + 1),
                    deleted_text: text.into(),
                    cursor_id,
                });
                let swapped = format!("{}{}", chars[1], chars[0]);
                events.push(Event::Insert {
                    position: pos - 1,
                    text: swapped.into(),
                    cursor_id,
                });
            }
        }
    }
}

/// The cursor moves that start `Action::InsertLineBelow`: each cursor to the
/// end of its logical line (not a wrapped row's end), dropping any selection.
/// The newline that follows is a separate step, as Enter, so its edits are
/// computed from the cursors where they then are.
pub(crate) fn line_end_moves(state: &mut EditorState, cursors: &Cursors) -> Vec<Event> {
    if !state.show_cursors {
        return Vec::new();
    }
    let mut events = Vec::new();
    move_cursors(cursors, &mut events, true, |c| {
        logical_line_end(&mut state.buffer, c.position)
    });
    // A cursor already at its line's end, with no selection, stays put.
    events.retain(|e| {
        !matches!(e, Event::MoveCursor { old_position, new_position, old_anchor: None, .. }
            if old_position == new_position)
    });
    events
}

/// `Action::OpenLine` — insert a newline at each cursor without advancing it
/// (Emacs C-o: "open a blank line after the cursor"). The follow-up
/// `MoveCursor` cancels the advance `apply_insert` would otherwise make,
/// which is what distinguishes OpenLine from Enter.
fn handle_open_line(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    let line_ending = state.buffer.line_ending().insertion_str();
    let len = line_ending.len();
    for (cursor_id, cursor) in cursors.iter() {
        events.push(Event::Insert {
            position: cursor.position,
            text: line_ending.to_string().into(),
            cursor_id,
        });
        events.push(Event::MoveCursor {
            cursor_id,
            old_position: cursor.position + len,
            new_position: cursor.position,
            old_anchor: cursor.anchor,
            new_anchor: cursor.anchor,
            old_sticky_column: cursor.sticky_column,
            new_sticky_column: cursor.sticky_column,
        });
    }
}

/// `Action::RemoveSecondaryCursors` — drop every cursor except the original
/// (lowest id) and clear all anchors, cancelling Emacs mark mode.
fn remove_secondary_cursors(cursors: &Cursors, events: &mut Vec<Event>) {
    let first_id = cursors
        .iter()
        .map(|(id, _)| id)
        .min_by_key(|id| id.0)
        .expect("Should have at least one cursor");

    for (cursor_id, cursor) in cursors.iter() {
        if cursor_id != first_id {
            events.push(Event::RemoveCursor {
                cursor_id,
                position: cursor.position,
                anchor: cursor.anchor,
                sticky_column: cursor.sticky_column,
            });
        }
        // Clear the anchor (and reset deselect_on_move) for every cursor.
        events.push(Event::ClearAnchor { cursor_id });
    }
}

/// `Action::SelectWord` — select the word each cursor is in or adjacent to.
fn select_word(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    for (cursor_id, cursor) in cursors.iter() {
        // Find the start of the current word, then its end from that start
        // (not from the cursor) so the whole word is selected.
        let word_start = find_word_start(&state.buffer, cursor.position);
        let word_end = find_word_end(&state.buffer, word_start);

        if word_start < word_end {
            add_move_cursor_event(
                events,
                cursor_id,
                cursor.position,
                word_end,
                cursor.anchor,
                Some(word_start),
                cursor.sticky_column,
            );
        }
    }
}

/// `Action::SelectLine` — select the entire line (including its newline)
/// under each cursor.
///
/// Literally that, and only that: the Selection menu, the palette command and
/// the keybinding list all name it "the current line", and the gutter and
/// terminal-grid gestures dispatch it to select the one line they were aimed
/// at. [`expand_line_selection`] is the one that grows a selection.
fn select_line(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    for (cursor_id, cursor) in cursors.iter() {
        // Both edges come from the piece tree, not the line *reader*: the
        // reader hands a long line back in `MAX_LINE_BYTES` pieces, and a piece
        // boundary is a read budget rather than the end of anything, so on a
        // file that is one enormous line this used to select the first ~100 KB
        // and call it the line (the hazard #1806 names, and the reason
        // `logical_line_start` exists).
        let line_start = logical_line_start(&mut state.buffer, cursor.position);
        let len = state.buffer.len();
        // One past the terminator, so the newline is taken in; a last line
        // without one ends where the buffer does.
        let line_end = state
            .buffer
            .next_line_start_within(cursor.position, len)
            .unwrap_or(len);
        add_move_cursor_event(
            events,
            cursor_id,
            cursor.position,
            line_end,
            cursor.anchor,
            Some(line_start),
            cursor.sticky_column,
        );
    }
}

/// `Action::ExpandLineSelection` — grow each cursor's selection to whole lines,
/// taking in the line the head is on.
///
/// With no selection that is the line under the cursor, newline included; with
/// one, the existing selection is kept and squared off to line boundaries
/// rather than thrown away. Because a line's end and the next line's start are
/// the same offset, the head lands on the next line and repeating the action
/// walks one line further down each time — VS Code's `expandLineSelection`,
/// which is what `Ctrl+L` is bound to (issue #3495). Pressing `Ctrl+L` twice
/// used to select exactly one line and march it down the file.
///
/// The span is read lowest-edge-first, so an upward selection squares off over
/// the lines it already covers instead of shrinking to the head's line.
///
/// The line edges come from the piece tree, not from the line *reader*: the
/// reader hands back a long line in `MAX_LINE_BYTES` pieces, and a piece
/// boundary is a read budget rather than the end of anything, so on a file that
/// is one enormous line it would select to byte 100,000 and call it a line (the
/// hazard [`logical_line_start`] and [`logical_line_end`] exist to keep out).
fn expand_line_selection(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    for (cursor_id, cursor) in cursors.iter() {
        let (low, high) = match cursor.anchor {
            Some(anchor) if anchor > cursor.position => (cursor.position, anchor),
            Some(anchor) => (anchor, cursor.position),
            None => (cursor.position, cursor.position),
        };
        let low_line_start = logical_line_start(&mut state.buffer, low);
        let len = state.buffer.len();
        // One past the line's terminator — so the newline is taken in, and the
        // head sits where the next line begins, ready for the next press. A
        // last line without a terminator ends where the buffer does.
        let high_line_end = state
            .buffer
            .next_line_start_within(high, len)
            .unwrap_or(len);
        add_move_cursor_event(
            events,
            cursor_id,
            cursor.position,
            high_line_end,
            cursor.anchor,
            Some(low_line_start),
            cursor.sticky_column,
        );
    }
}

/// `Action::ExpandSelection` — grow each cursor's selection by a word. With an
/// existing selection, extend one word to the right; otherwise select from the
/// cursor to the end of the current (or next) word.
fn expand_selection(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    for (cursor_id, cursor) in cursors.iter() {
        if let Some(anchor) = cursor.anchor {
            // Already selecting — expand by one word to the right.
            let next_word_start = find_word_start_right(&state.buffer, cursor.position);
            let new_end = find_word_end(&state.buffer, next_word_start);
            add_move_cursor_event(
                events,
                cursor_id,
                cursor.position,
                new_end,
                cursor.anchor,
                Some(anchor),
                cursor.sticky_column,
            );
        } else {
            // No selection — select from the cursor to the end of the word.
            let word_start = find_word_start(&state.buffer, cursor.position);
            let word_end = find_word_end(&state.buffer, cursor.position);

            // On a non-word char, or at a word end, jump to the next word's end.
            let (final_start, final_end) = if word_start == word_end || cursor.position == word_end
            {
                let next_start = find_word_start_right(&state.buffer, cursor.position);
                let next_end = find_word_end(&state.buffer, next_start);
                (cursor.position, next_end)
            } else {
                (cursor.position, word_end)
            };

            add_move_cursor_event(
                events,
                cursor_id,
                cursor.position,
                final_end,
                cursor.anchor,
                Some(final_start),
                cursor.sticky_column,
            );
        }
    }
}

fn handle_toggle_case(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    // Toggle case of char under cursor (vim ~ behavior) and advance cursor
    for (cursor_id, cursor) in cursors.iter() {
        let pos = cursor.position;
        let buf_len = state.buffer.len();
        if pos >= buf_len {
            continue;
        }
        let next_pos = state.buffer.next_grapheme_boundary(pos);
        if next_pos <= pos || next_pos > buf_len {
            continue;
        }
        let text = state.get_text_range(pos, next_pos);
        if text.is_empty() || text == "\n" || text == "\r\n" {
            continue;
        }
        let toggled: String = text
            .chars()
            .map(|c| {
                if c.is_uppercase() {
                    c.to_lowercase().to_string()
                } else {
                    c.to_uppercase().to_string()
                }
            })
            .collect();
        if toggled != text {
            events.push(Event::Delete {
                range: pos..next_pos,
                deleted_text: text.into(),
                cursor_id,
            });
            events.push(Event::Insert {
                position: pos,
                text: toggled.into(),
                cursor_id,
            });
        }
        // Advance cursor to next character
        let advance_pos = next_pos.min(buf_len);
        events.push(Event::MoveCursor {
            cursor_id,
            old_position: pos,
            new_position: advance_pos,
            old_anchor: cursor.anchor,
            new_anchor: None,
            old_sticky_column: cursor.sticky_column,
            new_sticky_column: None,
        });
    }
}

fn handle_sort_lines(state: &mut EditorState, cursors: &Cursors, events: &mut Vec<Event>) {
    // Sort selected lines alphabetically
    // Process cursors in reverse order to avoid position shifts
    let line_ending = state.buffer.line_ending().insertion_str();
    let mut selections: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| cursor.selection_range().map(|range| (cursor_id, range)))
        .collect();
    selections.sort_by_key(|(_, range)| std::cmp::Reverse(range.start));

    for (cursor_id, range) in selections {
        let text = state.get_text_range(range.start, range.end);
        // Split into lines, preserving the original line ending style
        let mut lines: Vec<&str> = text.lines().collect();
        // Check if original text ends with a newline
        let ends_with_newline = text.ends_with('\n') || text.ends_with("\r\n");

        if lines.len() > 1 {
            lines.sort();
            let mut sorted_text = lines.join(line_ending);
            if ends_with_newline {
                sorted_text.push_str(line_ending);
            }

            if sorted_text != text {
                events.push(Event::Delete {
                    range: range.clone(),
                    deleted_text: text.into(),
                    cursor_id,
                });
                events.push(Event::Insert {
                    position: range.start,
                    text: sorted_text.into(),
                    cursor_id,
                });
            }
        }
    }
}

fn handle_duplicate_line(
    state: &mut EditorState,
    cursors: &Cursors,
    events: &mut Vec<Event>,
    estimated_line_length: usize,
    above: bool,
) {
    // Keep one copy per cursor, including cursors whose line ranges overlap.
    let mut cursor_data: Vec<_> = cursors
        .iter()
        .filter_map(|(cursor_id, cursor)| {
            if let Some(range) = cursor.selection_range() {
                // Has selection: duplicate selected lines
                let start_line = state.buffer.get_line_number(range.start);
                let end_line = state
                    .buffer
                    .get_line_number(range.end.saturating_sub(1).max(range.start));
                let line_start = state.buffer.line_start_offset(start_line)?;
                // Get end of last line
                let mut iter = state.buffer.line_iterator(
                    state.buffer.line_start_offset(end_line)?,
                    estimated_line_length,
                );
                let end_line_start = iter.current_position();
                iter.next_line().map(|(_, content)| {
                    let line_end = end_line_start + content.len();
                    (cursor_id, line_start, line_end)
                })
            } else {
                // No selection: duplicate current line
                let mut iter = state
                    .buffer
                    .line_iterator(cursor.position, estimated_line_length);
                let line_start = iter.current_position();
                iter.next_line().map(|(_, content)| {
                    let line_end = line_start + content.len();
                    (cursor_id, line_start, line_end)
                })
            }
        })
        .collect();
    cursor_data.sort_by_key(|(_, start, end)| if above { *start } else { *end });

    let line_ending = state.buffer.line_ending().insertion_str();
    let mut inserted_before = 0;
    let mut previous_position = None;
    let mut lower_position_shift = 0;
    let mut copies = Vec::with_capacity(cursor_data.len());
    for (cursor_id, line_start, line_end) in cursor_data {
        let mut text = state.get_text_range(line_start, line_end);
        let has_trailing_newline = text.ends_with('\n');
        let position = if above { line_start } else { line_end };
        if previous_position != Some(position) {
            lower_position_shift = inserted_before;
            previous_position = Some(position);
        }
        let separator = if has_trailing_newline {
            0
        } else {
            line_ending.len()
        };
        if !has_trailing_newline {
            if above {
                text.push_str(line_ending);
            } else {
                text.insert_str(0, line_ending);
            }
        }
        let copy_start = position + inserted_before + if above { 0 } else { separator };
        let cursor = cursors.get(cursor_id).expect("duplicate cursor exists");
        // Bulk edits add the lower-position shift to an explicit move only
        // when that cursor's insertion is at its original position. Anchors
        // are always final coordinates.
        let implicit_shift = if position == cursor.position {
            lower_position_shift
        } else {
            0
        };
        let new_position = copy_start + (cursor.position - line_start) - implicit_shift;
        let new_anchor = cursor
            .anchor
            .map(|anchor| copy_start + (anchor - line_start));
        inserted_before += text.len();
        copies.push((cursor_id, position, text, new_position, new_anchor));
    }

    // Equal-position insertions prepend too: emit them in reverse copy order.
    for (cursor_id, position, text, new_position, new_anchor) in copies.into_iter().rev() {
        let old_position = position + text.len();
        events.push(Event::Insert {
            position,
            text: text.into(),
            cursor_id,
        });
        events.push(Event::MoveCursor {
            cursor_id,
            old_position,
            new_position,
            old_anchor: None,
            new_anchor,
            old_sticky_column: None,
            new_sticky_column: None,
        });
    }
}

/// Convert an action into a sequence of events that can be applied to the editor state
///
/// # Parameters
/// * `state` - The current editor state
/// * `action` - The action to convert
/// * `tab_size` - Number of spaces per tab
/// * `auto_indent` - Whether auto-indent is enabled
/// * `auto_close` - Whether auto-close brackets/quotes is enabled
/// * `auto_surround` - Whether to surround selections with matching pairs
/// * `estimated_line_length` - Estimated bytes per line for large files
/// * `viewport_height` - Height of the viewport in lines (for PageUp/PageDown)
///
/// # Returns
/// * `Some(Vec<Event>)` - Events to apply for this action
/// * `None` - If the action doesn't generate events (like Quit, Save, etc.)
///
/// Applies the buffer's configured edit rules (its language's `edit_rules`)
/// but none that plugins registered; see [`action_to_events_with_edit_rules`].
#[allow(clippy::too_many_arguments)]
pub fn action_to_events(
    state: &mut EditorState,
    cursors: &mut Cursors,
    action: Action,
    tab_size: usize,
    auto_indent: bool,
    auto_close: bool,
    auto_surround: bool,
    estimated_line_length: usize,
    viewport_height: u16,
) -> Option<Vec<Event>> {
    action_to_events_with_edit_rules(
        state,
        cursors,
        action,
        tab_size,
        auto_indent,
        auto_close,
        auto_surround,
        estimated_line_length,
        viewport_height,
        None,
        RuleReach::Line,
        None,
    )
}

/// [`action_to_events`], with the plugin-registered edit rules too (see
/// [`crate::input::edit_rules`]); `rule_reach` says which of the rules'
/// rewrites the key takes. With a `language_lookup`, a cursor on a content
/// line of an embedded region (a fenced code block) uses that region's
/// language's edit rules, `auto_indent` and indentation rules.
#[allow(clippy::too_many_arguments)]
pub fn action_to_events_with_edit_rules(
    state: &mut EditorState,
    cursors: &mut Cursors,
    action: Action,
    tab_size: usize,
    auto_indent: bool,
    auto_close: bool,
    auto_surround: bool,
    estimated_line_length: usize,
    viewport_height: u16,
    edit_rules: Option<&EditRuleRegistry>,
    rule_reach: RuleReach,
    language_lookup: Option<&LanguageLookup<'_>>,
) -> Option<Vec<Event>> {
    // For virtual buffers with hidden cursors, ignore movement and editing actions
    if !state.show_cursors && action.is_movement_or_editing() {
        return None;
    }

    let mut events = Vec::new();

    // Entries queued by a previous action whose events never applied must
    // not leak into this action's cursor moves.
    state.pending_virtual_lines.clear();

    // Convert block selection to multi-cursor before processing editing actions
    // This allows normal multi-cursor logic to handle typing, deletion, etc.
    let mut block_pads: Vec<(CursorId, usize)> = Vec::new();
    if action.is_editing() {
        let (cursor_events, pads) = convert_block_selection_to_cursors(state, cursors);
        for event in &cursor_events {
            state.apply(cursors, event);
        }
        events.extend(cursor_events);
        block_pads = pads;
    }

    match action {
        // Character input - insert at each cursor
        Action::InsertChar(ch) => {
            insert_char_events(
                state,
                cursors,
                &mut events,
                ch,
                tab_size,
                auto_indent,
                auto_close,
                auto_surround,
                &block_pads,
                language_lookup,
            );
        }

        // Enter, Shift+Tab and Tab first offer each cursor to the buffer's
        // edit rules (its language's config, then plugins'); the cursors no
        // rule handles get the key's normal edit, in the same event list
        // (one undo step).
        Action::InsertNewline => {
            let languages = cursor_languages(state, cursors, language_lookup);
            let rules_from = events.len();
            let ruled = apply_edit_rules(
                state,
                cursors,
                &mut events,
                EditRuleTrigger::Newline,
                edit_rules,
                rule_reach,
                &languages,
            );
            let rest = match &ruled {
                Some(r) => r.rest.as_ref(),
                None => Some(&*cursors),
            };
            if let Some(rest) = rest {
                let from = events.len();
                handle_insert_newline(
                    state,
                    rest,
                    &mut events,
                    tab_size,
                    auto_indent,
                    auto_close,
                    estimated_line_length,
                    &languages,
                );
                let to = events.len();
                rebase_moves_onto_edits(&mut events, rules_from..from, from..to, |id, old| {
                    rest.get(id).map_or(old, |c| c.position)
                });
            }
        }

        Action::DedentSelection => {
            let languages = cursor_languages(state, cursors, language_lookup);
            let rules_from = events.len();
            let ruled = apply_edit_rules(
                state,
                cursors,
                &mut events,
                EditRuleTrigger::Dedent,
                edit_rules,
                rule_reach,
                &languages,
            );
            let rest = match &ruled {
                Some(r) => r.rest.as_ref(),
                None => Some(&*cursors),
            };
            if let Some(rest) = rest {
                let from = events.len();
                handle_dedent_selection(state, rest, &mut events, tab_size, estimated_line_length);
                let to = events.len();
                rebase_moves_onto_edits(&mut events, rules_from..from, from..to, |id, old| {
                    rest.get(id).map_or(old, |c| c.position)
                });
            }
        }

        Action::InsertTab => {
            // A selection anywhere makes Tab indent the selected lines
            // (#3666); rules only stand in for Tab's plain insert.
            let any_selection = cursors.iter().any(|(_, c)| c.selection_range().is_some());
            let ruled = if any_selection {
                None
            } else {
                let languages = cursor_languages(state, cursors, language_lookup);
                apply_edit_rules(
                    state,
                    cursors,
                    &mut events,
                    EditRuleTrigger::Indent,
                    edit_rules,
                    rule_reach,
                    &languages,
                )
            };
            let rest = match &ruled {
                Some(r) => r.rest.as_ref(),
                None => Some(&*cursors),
            };
            if let Some(rest) = rest {
                handle_insert_tab(state, rest, &mut events, tab_size, estimated_line_length);
            }
        }

        // Basic movement - move each cursor
        // Uses grapheme cluster boundaries for proper handling of combining characters
        Action::MoveLeft => {
            // Collapse selection to LEFT edge when deselect_on_move (issue #1566).
            let vs_mode = state.buffer_settings.virtual_space;
            move_each_cursor_with_sticky(cursors, &mut events, |c| {
                if c.deselect_on_move {
                    if let Some(range) = c.selection_range() {
                        return (range.start, None);
                    }
                }
                // On a virtual line below the buffer end, Left moves along
                // that line's columns and stops at column 0 (leaving the
                // virtual line vertically is a click/Up away).
                if cursor_virtual_lines(vs_mode, &state.buffer, c) > 0 {
                    let col = c.sticky_column.unwrap_or(0);
                    return (c.position, Some(col.saturating_sub(1)));
                }
                // In virtual space, step back one column before bytes move.
                if cursor_virtual_columns(vs_mode, &state.buffer, c) > 0 {
                    return (c.position, c.sticky_column.map(|s| s - 1));
                }
                let p = state.buffer.prev_grapheme_boundary(c.position);
                (adjust_position_for_crlf_left(&state.buffer, p), None)
            });
        }

        Action::MoveRight => {
            // Collapse selection to RIGHT edge when deselect_on_move (issue #1566).
            let max_pos = max_cursor_position(&state.buffer);
            let vs_mode = state.buffer_settings.virtual_space;
            move_each_cursor_with_sticky(cursors, &mut events, |c| {
                if c.deselect_on_move {
                    if let Some(range) = c.selection_range() {
                        return (range.end.min(max_pos), None);
                    }
                }
                // On a virtual line below the buffer end, Right advances the
                // column (measured from the empty virtual line's start).
                if cursor_virtual_lines(vs_mode, &state.buffer, c) > 0 {
                    return (c.position, Some(c.sticky_column.unwrap_or(0) + 1));
                }
                // In virtual space, Right at a line's content end stays on
                // the line and advances the goal column past the width.
                if vs_mode.cursor_beyond_eol()
                    && c.anchor.is_none()
                    && c.selection_mode != SelectionMode::Block
                {
                    if let Some(width) = line_width_at_content_end(&state.buffer, c.position) {
                        let vcols = c.sticky_column.map_or(0, |s| s.saturating_sub(width));
                        return (c.position, Some(width + vcols + 1));
                    }
                }
                (
                    next_position_for_crlf(&state.buffer, c.position, max_pos),
                    None,
                )
            });
        }

        Action::MoveUp => {
            handle_vertical_up(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                false,
                false,
            );
        }

        Action::MoveDown => {
            handle_vertical_down(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                false,
                false,
            );
        }

        // Vi NORMAL-mode `k`/`j`: like MoveUp/MoveDown but the caret is clamped
        // to the destination line's last character (it may never rest past it),
        // while the goal column is still remembered for the next vertical move.
        Action::ViMoveUp => {
            handle_vertical_up(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                false,
                true,
            );
        }

        Action::ViMoveDown => {
            handle_vertical_down(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                false,
                true,
            );
        }

        Action::MoveLineStart => {
            move_each_cursor(cursors, &mut events, |c| {
                logical_line_start(&mut state.buffer, c.position)
            });
        }

        Action::MoveLineEnd => {
            // Cursor lands at the first byte of line ending (LF: on \n; CRLF: on \r).
            move_each_cursor(cursors, &mut events, |c| {
                logical_line_end(&mut state.buffer, c.position)
            });
        }

        Action::MoveWordLeft => {
            move_each_cursor(cursors, &mut events, |c| {
                find_word_start_left(&state.buffer, c.position)
            });
        }

        Action::MoveWordRight => {
            move_each_cursor(cursors, &mut events, |c| {
                find_word_start_right(&state.buffer, c.position)
            });
        }

        Action::MoveWordEnd => {
            move_each_cursor(cursors, &mut events, |c| {
                find_word_end_right(&state.buffer, c.position)
            });
        }

        Action::ViMoveWordEnd => {
            move_each_cursor(cursors, &mut events, |c| {
                find_vi_word_end(&state.buffer, c.position)
            });
        }

        Action::MoveLeftInLine => {
            move_each_cursor(cursors, &mut events, |c| {
                let new_pos = state.buffer.prev_grapheme_boundary(c.position);
                let new_pos = adjust_position_for_crlf_left(&state.buffer, new_pos);
                let mut iter = state
                    .buffer
                    .line_iterator(c.position, estimated_line_length);
                let line_start = iter.next_line().map(|(ls, _)| ls).unwrap_or(0);
                new_pos.max(line_start)
            });
        }

        Action::MoveRightInLine => {
            let max_pos = max_cursor_position(&state.buffer);
            move_each_cursor(cursors, &mut events, |c| {
                let new_pos = next_position_for_crlf(&state.buffer, c.position, max_pos);
                let mut iter = state
                    .buffer
                    .line_iterator(c.position, estimated_line_length);
                let line_last_char = iter
                    .next_line()
                    .map(|(ls, lc)| {
                        let content_len = content_len_without_line_ending(&lc);
                        if content_len > 0 {
                            ls + content_len - 1
                        } else {
                            ls
                        }
                    })
                    .unwrap_or(max_pos);
                new_pos.min(line_last_char)
            });
        }

        Action::MoveDocumentStart => {
            move_each_cursor(cursors, &mut events, |_| 0);
        }

        Action::MoveDocumentEnd => {
            let max_pos = max_cursor_position(&state.buffer);
            move_each_cursor(cursors, &mut events, |_| max_pos);
        }

        Action::MovePageUp => {
            handle_page_up(
                state,
                cursors,
                &mut events,
                viewport_height,
                estimated_line_length,
                false,
            );
        }

        Action::MovePageDown => {
            handle_page_down(
                state,
                cursors,
                &mut events,
                viewport_height,
                estimated_line_length,
                false,
            );
        }

        // Selection movement - same as regular movement but keeps anchor
        // Uses grapheme cluster boundaries for proper handling of combining characters
        Action::SelectLeft => {
            select_each_cursor(cursors, &mut events, |c| {
                let p = state.buffer.prev_grapheme_boundary(c.position);
                adjust_position_for_crlf_left(&state.buffer, p)
            });
        }

        Action::SelectRight => {
            let max_pos = max_cursor_position(&state.buffer);
            select_each_cursor(cursors, &mut events, |c| {
                next_position_for_crlf(&state.buffer, c.position, max_pos)
            });
        }

        Action::SelectUp => {
            handle_vertical_up(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                true,
                false,
            );
        }

        Action::SelectDown => {
            handle_vertical_down(
                state,
                cursors,
                &mut events,
                estimated_line_length,
                true,
                false,
            );
        }

        Action::SelectToParagraphUp => {
            select_each_cursor(cursors, &mut events, |c| {
                find_paragraph_up(&mut state.buffer, c.position, estimated_line_length)
            });
        }

        Action::SelectToParagraphDown => {
            select_each_cursor(cursors, &mut events, |c| {
                paragraph_down_selection_position(
                    &mut state.buffer,
                    c.position,
                    estimated_line_length,
                )
            });
        }

        Action::MoveToParagraphUp => {
            move_each_cursor(cursors, &mut events, |c| {
                find_paragraph_up(&mut state.buffer, c.position, estimated_line_length)
            });
        }

        Action::MoveToParagraphDown => {
            move_each_cursor(cursors, &mut events, |c| {
                find_paragraph_down(&mut state.buffer, c.position, estimated_line_length)
            });
        }

        Action::SelectLineStart => {
            select_each_cursor(cursors, &mut events, |c| {
                logical_line_start(&mut state.buffer, c.position)
            });
        }

        Action::SelectLineEnd => {
            // Cursor lands at the first byte of line ending (LF: on \n; CRLF: on \r).
            select_each_cursor(cursors, &mut events, |c| {
                logical_line_end(&mut state.buffer, c.position)
            });
        }

        Action::SelectWordLeft => {
            select_each_cursor(cursors, &mut events, |c| {
                find_word_start_left(&state.buffer, c.position)
            });
        }

        Action::SelectWordRight => {
            select_each_cursor(cursors, &mut events, |c| {
                find_word_start_right(&state.buffer, c.position)
            });
        }

        Action::SelectWordEnd => {
            select_each_cursor(cursors, &mut events, |c| {
                find_word_end_right(&state.buffer, c.position)
            });
        }

        Action::ViSelectWordEnd => {
            select_each_cursor(cursors, &mut events, |c| {
                find_vi_word_end(&state.buffer, c.position)
            });
        }

        Action::SelectDocumentStart => {
            select_each_cursor(cursors, &mut events, |_| 0);
        }

        Action::SelectDocumentEnd => {
            let max_pos = max_cursor_position(&state.buffer);
            select_each_cursor(cursors, &mut events, |_| max_pos);
        }

        Action::SelectPageUp => {
            handle_page_up(
                state,
                cursors,
                &mut events,
                viewport_height,
                estimated_line_length,
                true,
            );
        }

        Action::SelectPageDown => {
            handle_page_down(
                state,
                cursors,
                &mut events,
                viewport_height,
                estimated_line_length,
                true,
            );
        }

        Action::SelectAll => {
            // Select entire buffer for primary cursor only
            // Note: RemoveSecondaryCursors is handled in handle_key, not as an event
            let primary_id = cursors.primary_id();
            let primary_cursor = cursors.primary();
            let max_pos = max_cursor_position(&state.buffer);
            add_move_cursor_event(
                &mut events,
                primary_id,
                primary_cursor.position,
                max_pos,
                primary_cursor.anchor,
                Some(0),
                primary_cursor.sticky_column,
            );
        }

        Action::SelectWord => {
            select_word(state, cursors, &mut events);
        }

        Action::DeleteBackward => {
            handle_delete_backward(
                state,
                cursors,
                &mut events,
                tab_size,
                auto_close,
                estimated_line_length,
            );
        }

        Action::DeleteForward => {
            handle_delete_forward(state, cursors, &mut events);
        }

        Action::DeleteWordBackward => {
            delete_by_boundary(state, cursors, &mut events, |buf, c| {
                let start = find_word_start_left(buf, c.position);
                (start < c.position).then_some(start..c.position)
            });
        }

        Action::DeleteWordForward => {
            delete_by_boundary(state, cursors, &mut events, |buf, c| {
                let end = find_word_start_right(buf, c.position);
                (c.position < end).then_some(c.position..end)
            });
        }

        Action::DeleteViWordEnd => {
            // +1 because vim 'de' is inclusive of the last character
            delete_by_boundary(state, cursors, &mut events, |buf, c| {
                let end = (find_vi_word_end(buf, c.position) + 1).min(buf.len());
                (c.position < end).then_some(c.position..end)
            });
        }

        Action::DeleteLine => {
            handle_delete_line(state, cursors, &mut events, estimated_line_length);
        }

        Action::DeleteToLineEnd => {
            handle_delete_to_line_end(state, cursors, &mut events, estimated_line_length);
        }

        Action::DeleteToLineStart => {
            handle_delete_to_line_start(state, cursors, &mut events, estimated_line_length);
        }

        Action::MoveLineUp => {
            move_lines(
                state,
                cursors,
                &mut events,
                LineMoveDirection::Up,
                estimated_line_length,
            );
        }

        Action::MoveLineDown => {
            move_lines(
                state,
                cursors,
                &mut events,
                LineMoveDirection::Down,
                estimated_line_length,
            );
        }

        Action::TransposeChars => {
            handle_transpose_chars(state, cursors, &mut events);
        }

        Action::ToUpperCase => {
            transform_case(state, cursors, &mut events, |s| s.to_uppercase());
        }

        Action::ToLowerCase => {
            transform_case(state, cursors, &mut events, |s| s.to_lowercase());
        }

        Action::ToggleCase => {
            handle_toggle_case(state, cursors, &mut events);
        }

        Action::SortLines => {
            handle_sort_lines(state, cursors, &mut events);
        }

        Action::OpenLine => {
            handle_open_line(state, cursors, &mut events);
        }

        Action::DuplicateLine => {
            handle_duplicate_line(state, cursors, &mut events, estimated_line_length, false);
        }

        Action::DuplicateLineAbove => {
            handle_duplicate_line(state, cursors, &mut events, estimated_line_length, true);
        }

        Action::Recenter => {
            // Scroll so that the cursor is centered in the view
            // This is handled specially - we emit a Recenter event
            events.push(Event::Recenter);
        }

        Action::SetMark => {
            // Set the selection anchor at the current cursor position
            // This starts a selection that extends as the cursor moves
            for (cursor_id, cursor) in cursors.iter() {
                events.push(Event::SetAnchor {
                    cursor_id,
                    position: cursor.position,
                });
            }
        }

        Action::CancelMark => {
            // Cancel the selection anchor at the current cursor position
            // This removes the ability to extend a selection on move
            for (cursor_id, _) in cursors.iter() {
                events.push(Event::CancelAnchor { cursor_id });
            }
        }

        Action::ClearMark => {
            // Clear the anchor and remove any existing selection
            for (cursor_id, _) in cursors.iter() {
                events.push(Event::ClearAnchor { cursor_id });
            }
        }

        Action::RemoveSecondaryCursors => {
            remove_secondary_cursors(cursors, &mut events);
        }

        Action::ScrollUp => {
            events.push(Event::Scroll { line_offset: -1 });
        }

        Action::ScrollDown => {
            events.push(Event::Scroll { line_offset: 1 });
        }

        // Actions that don't generate events
        Action::Quit
        | Action::ForceQuit
        | Action::Detach
        | Action::Save
        | Action::SaveAs
        | Action::SaveAll
        | Action::Open
        | Action::RecentFiles
        | Action::SwitchProject
        | Action::New
        | Action::Close
        | Action::CloseTab
        | Action::GotoLine
        | Action::ScanLineIndex
        | Action::NextBuffer
        | Action::PrevBuffer
        | Action::SwitchToPreviousTab
        | Action::SwitchToTabByName
        | Action::NavigateBack
        | Action::NavigateForward
        | Action::SplitHorizontal
        | Action::SplitVertical
        | Action::CloseSplit
        | Action::NextSplit
        | Action::PrevSplit
        | Action::NextPane
        | Action::PrevPane
        | Action::NextWindow
        | Action::PrevWindow
        | Action::ExtractTabToNewWorkspace
        | Action::Copy
        | Action::CopyWithTheme(_)
        | Action::CopyFilePath
        | Action::CopyRelativeFilePath
        | Action::Cut
        | Action::Paste
        | Action::YankWordForward
        | Action::YankWordBackward
        | Action::YankToLineEnd
        | Action::YankToLineStart
        | Action::YankViWordEnd
        | Action::AddCursorNextMatch
        | Action::AddCursorAbove
        | Action::AddCursorBelow
        | Action::AddCursorsToLineEnds
        | Action::CommandPalette
        | Action::QuickOpen
        | Action::QuickOpenBuffers
        | Action::QuickOpenFiles
        | Action::OpenLiveGrep
        | Action::ResumeLiveGrep
        | Action::ToggleUtilityDock
        | Action::OpenTerminalInDock
        | Action::CycleLiveGrepProvider
        | Action::ShowHelp
        | Action::ToggleLineWrap
        | Action::ToggleCurrentLineHighlight
        | Action::ToggleOccurrenceHighlight
        | Action::ToggleReadOnly
        | Action::TogglePageView
        | Action::SetPageWidth
        | Action::IncreaseSplitSize
        | Action::DecreaseSplitSize
        | Action::ToggleMaximizeSplit
        | Action::Undo
        | Action::Redo
        | Action::GoToMatchingBracket
        | Action::JumpToNextError
        | Action::JumpToPreviousError
        | Action::ShowKeyboardShortcuts
        | Action::ShowWarnings
        | Action::ShowStatusLog
        | Action::ShowLspStatus
        | Action::ShowRemoteIndicatorMenu
        | Action::ShowReadOnlyMenu
        | Action::ClearWarnings
        | Action::SmartHome
        | Action::SelectSmartHome
        | Action::MoveToIndentation
        | Action::ToggleComment
        | Action::DabbrevExpand
        | Action::ToggleFold
        | Action::SetBookmark(_)
        | Action::JumpToBookmark(_)
        | Action::ClearBookmark(_)
        | Action::ListBookmarks
        | Action::ToggleSearchCaseSensitive
        | Action::ToggleSearchWholeWord
        | Action::ToggleSearchRegex
        | Action::ToggleSearchConfirmEach
        | Action::StartMacroRecording
        | Action::StopMacroRecording
        | Action::PlayMacro(_)
        | Action::ToggleMacroRecording(_)
        | Action::ShowMacro(_)
        | Action::ListMacros
        | Action::PromptRecordMacro
        | Action::PromptPlayMacro
        | Action::PlayLastMacro
        | Action::PromptSaveMacroToInit
        | Action::PromptPromoteMacro
        | Action::PromptSetBookmark
        | Action::PromptJumpToBookmark
        | Action::PromptConfirm
        | Action::PromptConfirmWithText(_)
        | Action::PluginNextKey(_)
        | Action::PromptCancel
        | Action::PromptBackspace
        | Action::PromptDelete
        | Action::PromptMoveLeft
        | Action::PromptMoveRight
        | Action::PromptMoveStart
        | Action::PromptMoveEnd
        | Action::PromptSelectPrev
        | Action::PromptSelectNext
        | Action::PromptPageUp
        | Action::PromptPageDown
        | Action::PromptAcceptSuggestion
        | Action::PromptMoveWordLeft
        | Action::PromptMoveWordRight
        | Action::PromptDeleteWordForward
        | Action::PromptDeleteWordBackward
        | Action::PromptDeleteToLineEnd
        | Action::PromptCopy
        | Action::PromptCut
        | Action::PromptPaste
        | Action::PromptMoveLeftSelecting
        | Action::PromptMoveRightSelecting
        | Action::PromptMoveHomeSelecting
        | Action::PromptMoveEndSelecting
        | Action::PromptSelectWordLeft
        | Action::PromptSelectWordRight
        | Action::PromptSelectAll
        | Action::FileBrowserToggleHidden
        | Action::FileBrowserToggleDetectEncoding
        | Action::PopupSelectNext
        | Action::PopupSelectPrev
        | Action::PopupPageUp
        | Action::PopupPageDown
        | Action::PopupConfirm
        | Action::PopupCancel
        | Action::PopupFocus
        | Action::CompletionAccept
        | Action::CompletionDismiss
        | Action::ToggleFileExplorer
        | Action::ToggleFileExplorerSide
        | Action::ToggleMenuBar
        | Action::ToggleTabBar
        | Action::ToggleStatusBar
        | Action::TogglePromptLine
        | Action::ToggleVerticalScrollbar
        | Action::ToggleHorizontalScrollbar
        | Action::FocusFileExplorer
        | Action::FocusEditor
        | Action::ToggleDockFocus
        | Action::FocusNextSidebarSection
        | Action::FocusPrevSidebarSection
        | Action::SetBackground
        | Action::SetBackgroundBlend
        | Action::FileExplorerUp
        | Action::FileExplorerDown
        | Action::FileExplorerPageUp
        | Action::FileExplorerPageDown
        | Action::FileExplorerExpand
        | Action::FileExplorerCollapse
        | Action::FileExplorerOpen
        | Action::FileExplorerRefresh
        | Action::FileExplorerNewFile
        | Action::FileExplorerNewDirectory
        | Action::FileExplorerDelete
        | Action::FileExplorerRename
        | Action::FileExplorerToggleHidden
        | Action::FileExplorerToggleGitignored
        | Action::FileExplorerSearchClear
        | Action::FileExplorerSearchBackspace
        | Action::FileExplorerCopy
        | Action::FileExplorerCut
        | Action::FileExplorerPaste
        | Action::FileExplorerDuplicate
        | Action::FileExplorerCopyFullPath
        | Action::FileExplorerCopyRelativePath
        | Action::FileExplorerExtendSelectionUp
        | Action::FileExplorerExtendSelectionDown
        | Action::FileExplorerToggleSelect
        | Action::FileExplorerSelectAll
        | Action::LspCompletion
        | Action::LspGotoDefinition
        | Action::LspReferences
        | Action::LspImplementation
        | Action::LspRename
        | Action::LspHover
        | Action::LspSignatureHelp
        | Action::LspCodeActions
        | Action::LspRestart
        | Action::LspStop
        | Action::LspToggleForBuffer
        | Action::ToggleInlayHints
        | Action::ToggleMouseHover
        | Action::ToggleLineNumbers
        | Action::ToggleLineNumbersCurrentBuffer
        | Action::ToggleLineWrapCurrentBuffer
        | Action::ToggleVirtualSpaceCurrentBuffer
        | Action::ToggleIndentationGuideCurrentBuffer
        | Action::ToggleFoldIndicatorsCurrentBuffer
        | Action::ToggleCurrentLineHighlightCurrentBuffer
        | Action::ToggleOccurrenceHighlightCurrentBuffer
        | Action::TriggerWaveAnimation
        | Action::ToggleScrollSync
        | Action::ToggleMouseCapture
        | Action::DumpConfig
        | Action::DumpUiTree
        | Action::RedrawScreen
        | Action::Search
        | Action::FindInSelection
        | Action::FindNext
        | Action::FindPrevious
        | Action::FindSelectionNext
        | Action::FindSelectionPrevious
        | Action::ClearSearch
        | Action::Replace
        | Action::QueryReplace
        | Action::MenuActivate
        | Action::MenuClose
        | Action::MenuLeft
        | Action::MenuRight
        | Action::MenuUp
        | Action::MenuDown
        | Action::MenuExecute
        | Action::MenuOpen(_)
        | Action::SwitchKeybindingMap(_)
        | Action::PluginAction(_)
        | Action::None
        | Action::ScrollTabsLeft
        | Action::ScrollTabsRight
        | Action::InspectThemeAtCursor
        | Action::SelectTheme
        | Action::SelectKeybindingMap
        | Action::SelectCursorStyle
        | Action::SelectLocale
        | Action::Revert
        | Action::ToggleAutoRevert
        | Action::ReviewInterruptedSaves
        | Action::UpdateFresh
        | Action::OpenUpdateLog
        | Action::FormatBuffer
        | Action::TrimTrailingWhitespace
        | Action::EnsureFinalNewline
        | Action::OpenTerminal
        | Action::OpenTerminalRight
        | Action::OpenTerminalBelow
        | Action::CloseTerminal
        | Action::RestartTerminal
        | Action::FocusTerminal
        | Action::TerminalEscape
        | Action::ToggleKeyboardCapture
        | Action::TerminalPaste
        | Action::SendSelectionToTerminal
        | Action::OpenSettings
        | Action::CloseSettings
        | Action::SettingsSave
        | Action::SettingsReset
        | Action::SettingsToggleFocus
        | Action::SettingsActivate
        | Action::SettingsSearch
        | Action::SettingsHelp
        | Action::SettingsIncrement
        | Action::SettingsDecrement
        | Action::SettingsInherit
        | Action::SetTabSize
        | Action::SetLineEnding
        | Action::SetEncoding
        | Action::ReloadWithEncoding
        | Action::SetLanguage
        | Action::ToggleIndentationStyle
        | Action::ToggleTabIndicators
        | Action::ToggleWhitespaceIndicators
        | Action::ToggleDebugHighlights
        | Action::ResetBufferSettings
        | Action::ShellCommand
        | Action::ShellCommandReplace
        | Action::CalibrateInput
        | Action::EventDebug
        | Action::SuspendProcess
        | Action::LoadPluginFromBuffer
        | Action::InitReload
        | Action::InitEdit
        | Action::InitCheck
        | Action::OpenKeybindingEditor
        | Action::AddRuler
        | Action::RemoveRuler
        | Action::CompositeNextHunk
        | Action::CompositePrevHunk
        | Action::WorkspaceTrustTrust
        | Action::WorkspaceTrustRestrict
        | Action::WorkspaceTrustBlock
        | Action::WorkspaceTrustPrompt => return None,

        // Two steps, each applied before the next is computed: the Editor
        // runs it (`Editor::insert_line_below`), with [`line_end_moves`].
        Action::InsertLineBelow => return None,

        // Block/rectangular selection actions
        Action::BlockSelectLeft => {
            block_select_action(state, cursors, &mut events, BlockDirection::Left);
        }

        Action::BlockSelectRight => {
            block_select_action(state, cursors, &mut events, BlockDirection::Right);
        }

        Action::BlockSelectUp => {
            block_select_action(state, cursors, &mut events, BlockDirection::Up);
        }

        Action::BlockSelectDown => {
            block_select_action(state, cursors, &mut events, BlockDirection::Down);
        }

        Action::SelectLine => {
            select_line(state, cursors, &mut events);
        }

        Action::ExpandLineSelection => {
            expand_line_selection(state, cursors, &mut events);
        }

        Action::ExpandSelection => {
            expand_selection(state, cursors, &mut events);
        }
    }

    Some(events)
}

#[cfg(test)]
mod tests {
    use crate::model::filesystem::StdFileSystem;
    use std::sync::Arc;

    fn test_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
        Arc::new(StdFileSystem)
    }
    use super::*;
    use crate::model::cursor::Cursors;
    use crate::model::event::{CursorId, Event};
    use crate::state::EditorState;

    /// A vertical motion finds the line above as well as the line below, and
    /// finds them on lines that are long.
    ///
    /// Both directions are bounded, because unbounded each is a scan of
    /// everything above or below the cursor on a file that is one enormous
    /// line, paid per keypress. A bound is also a claim — "past here there is
    /// no line" — and a bound sized for the pathological file makes the claim
    /// falsely on the merely-long one: a file of hundred-kilobyte lines has
    /// real lines above and below, and `k` and `j` do nothing at all.
    ///
    /// The upward search is the one that had no bound of its own: it read the
    /// previous line through the line iterator, which scans back a few hundred
    /// bytes for the line's break and gives up silently when the line is longer
    /// than that.
    #[test]
    fn vertical_motion_finds_the_line_above_and_below_on_long_lines() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Three lines, each far longer than any per-keypress scan should be
        // sized for, and far longer than the line iterator's own look-back.
        let width = 200 * 1024;
        let text: String = (0..3).map(|_| format!("{}\n", "x".repeat(width))).collect();
        let second_line = width + 1;
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.into(),
                cursor_id: CursorId(0),
            },
        );

        // Down, from the first line to the second.
        assert_eq!(
            next_logical_line(&mut state.buffer, 0, 0).map(|(start, _)| start),
            Some(second_line),
            "no line below a {width}-byte line: `j` does nothing"
        );

        // And back up.
        match previous_logical_line(&mut state.buffer, second_line, 0) {
            LineAbove::Found(start, _) => assert_eq!(
                start, 0,
                "the line above the second one starts at the top of the buffer"
            ),
            LineAbove::TopOfBuffer => {
                panic!("the second line is not the first: there is a line above it")
            }
            LineAbove::OutOfReach => {
                panic!("no line above a {width}-byte line: `k` does nothing")
            }
        }

        // The first line really is the first: nothing above it, and that is a
        // different answer from "further than I looked".
        assert!(
            matches!(
                previous_logical_line(&mut state.buffer, 0, 0),
                LineAbove::TopOfBuffer
            ),
            "the first line has nothing above it"
        );
    }

    /// Converting a block selection to cursors gives each new cursor an id no
    /// live cursor has. Ids are not contiguous once a cursor has been removed
    /// (an Alt-click does that), so allocating from the cursor count would
    /// reuse a live id, and the `AddCursor` would silently overwrite it.
    #[test]
    fn block_selection_to_cursors_does_not_reuse_live_ids() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "aaaa\nbbbb\ncccc\n".into(),
                cursor_id: CursorId(0),
            },
        );

        // Ids {0, 2}: the 1 between them was removed. Cursor 2 holds a block
        // from line 1, column 0 to line 2, column 2.
        let mut block = crate::model::cursor::Cursor::new(12);
        block.start_block_selection(1, 0);
        cursors.insert_with_id(CursorId(2), block);
        assert_eq!(cursors.count(), 2);

        let (events, _pads) = convert_block_selection_to_cursors(&mut state, &mut cursors);
        let added: Vec<CursorId> = events
            .iter()
            .filter_map(|e| match e {
                Event::AddCursor { cursor_id, .. } => Some(*cursor_id),
                _ => None,
            })
            .collect();
        assert!(!added.is_empty(), "a two-line block adds a cursor");
        for id in added {
            assert!(
                cursors.get(id).is_none(),
                "the block conversion reused live cursor id {id:?}"
            );
        }
    }

    #[test]
    fn test_backspace_deletes_newline() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "Hello\nWorld"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Hello\nWorld".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        assert_eq!(state.buffer.to_string().unwrap(), "Hello\nWorld");
        assert_eq!(cursors.primary().position, 11);

        // Move cursor to position 6 (beginning of "World")
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 0,
                new_position: 6,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(cursors.primary().position, 6);

        // Press Backspace - should delete the newline at position 5
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        println!("Generated events: {:?}", events);

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "HelloWorld");
        assert_eq!(cursors.primary().position, 5);
    }

    #[test]
    fn test_move_down_basic() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert three lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Line1\nLine2\nLine3".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to start of file
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 17,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(cursors.primary().position, 0);

        // Move down - should go to position 6 (start of Line2)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(*new_position, 6, "Cursor should move to start of Line2");
        } else {
            panic!("Expected MoveCursor event");
        }

        state.apply(&mut cursors, &events[0]);
        assert_eq!(cursors.primary().position, 6);

        // Move down again - should go to position 12 (start of Line3)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(*new_position, 12, "Cursor should move to start of Line3");
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    /// Helper for the PageUp/PageDown goal-column tests: build a state with
    /// `content`, place the cursor at `position`, run `action` with a
    /// 3-row viewport, and return the resulting cursor position and sticky
    /// column.
    fn page_move(content: &str, position: usize, action: Action) -> (usize, Option<usize>) {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: content.to_string().into(),
                cursor_id: CursorId(0),
            },
        );
        let old_position = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position,
                new_position: position,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            action,
            4,
            false,
            false,
            true,
            80,
            3,
        )
        .unwrap();
        for event in &events {
            state.apply(&mut cursors, event);
        }
        (cursors.primary().position, cursors.primary().sticky_column)
    }

    /// PageDown resolves the goal column *visually* (wide-char aware), so it
    /// never lands inside a multi-byte character. From the end of "你a"
    /// (visual column 3), two lines down it must land after the first 好 of
    /// 你好好def (byte offset 6 in the line) — the old byte-column goal (4)
    /// landed mid-好.
    #[test]
    fn test_page_down_uses_visual_goal_column() {
        // Line starts: 0, 5, 18, 31.
        let content = "你a\n你好好def\n你好好def\n你好好def";
        let (pos, sticky) = page_move(content, 4, Action::MovePageDown);
        assert_eq!(pos, 18 + 6, "goal column 3 lands after the first 好");
        assert_eq!(sticky, Some(3), "sticky column is the visual column");
    }

    /// Same as `test_page_down_uses_visual_goal_column` for PageUp.
    #[test]
    fn test_page_up_uses_visual_goal_column() {
        // Line starts: 0, 13, 26.
        let content = "你好好def\n你好好def\n你a";
        let (pos, sticky) = page_move(content, 26 + 4, Action::MovePageUp);
        assert_eq!(pos, 6, "goal column 3 lands after the first 好");
        assert_eq!(sticky, Some(3), "sticky column is the visual column");
    }

    /// Build a state with virtual space `mode`, `content`, and the cursor at
    /// `position` with no sticky column.
    fn virtual_space_state(
        content: &str,
        position: usize,
        mode: crate::config::VirtualSpaceMode,
    ) -> (EditorState, Cursors) {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        state.buffer_settings.virtual_space = mode;
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: content.to_string().into(),
                cursor_id: CursorId(0),
            },
        );
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 0,
                new_position: position,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );
        (state, cursors)
    }

    fn run_action(state: &mut EditorState, cursors: &mut Cursors, action: Action) {
        let events =
            action_to_events(state, cursors, action, 4, false, false, true, 80, 24).unwrap();
        for event in &events {
            state.apply(cursors, event);
        }
    }

    /// With virtual space on, Right at a line's content end pins the byte
    /// position and walks the goal column out past the width; Left walks it
    /// back before any bytes move.
    #[test]
    fn test_move_right_left_traverse_virtual_space() {
        use crate::config::VirtualSpaceMode;
        use crate::model::virtual_space::cursor_virtual_columns;

        let (mut state, mut cursors) = virtual_space_state("ab\nxyz", 2, VirtualSpaceMode::On);

        run_action(&mut state, &mut cursors, Action::MoveRight);
        assert_eq!(cursors.primary().position, 2, "byte position stays at EOL");
        assert_eq!(cursors.primary().sticky_column, Some(3));
        assert_eq!(
            cursor_virtual_columns(VirtualSpaceMode::On, &state.buffer, cursors.primary()),
            1
        );

        run_action(&mut state, &mut cursors, Action::MoveRight);
        assert_eq!(cursors.primary().position, 2);
        assert_eq!(cursors.primary().sticky_column, Some(4));

        run_action(&mut state, &mut cursors, Action::MoveLeft);
        assert_eq!(cursors.primary().position, 2);
        assert_eq!(cursors.primary().sticky_column, Some(3));

        run_action(&mut state, &mut cursors, Action::MoveLeft);
        assert_eq!(cursors.primary().position, 2);
        assert_eq!(cursors.primary().sticky_column, Some(2), "back at the edge");

        // One more Left is a normal byte move.
        run_action(&mut state, &mut cursors, Action::MoveLeft);
        assert_eq!(cursors.primary().position, 1);
        assert_eq!(cursors.primary().sticky_column, None);
    }

    /// With virtual space off, Right at a line's content end wraps to the
    /// next line exactly as before.
    #[test]
    fn test_move_right_wraps_when_virtual_space_off() {
        use crate::config::VirtualSpaceMode;

        let (mut state, mut cursors) = virtual_space_state("ab\nxyz", 2, VirtualSpaceMode::Off);
        run_action(&mut state, &mut cursors, Action::MoveRight);
        assert_eq!(cursors.primary().position, 3, "moved to next line start");

        // The block-only tier keeps regular cursor movement clamped too.
        let (mut state, mut cursors) = virtual_space_state("ab\nxyz", 2, VirtualSpaceMode::Block);
        run_action(&mut state, &mut cursors, Action::MoveRight);
        assert_eq!(cursors.primary().position, 3);
    }

    /// Vertical movement onto a shorter line keeps the goal column; with
    /// virtual space on, the cursor is virtually at that column.
    #[test]
    fn test_vertical_movement_holds_virtual_column() {
        use crate::config::VirtualSpaceMode;
        use crate::model::virtual_space::cursor_virtual_columns;

        // Cursor at column 4 of the first line; the middle line is 2 wide.
        let (mut state, mut cursors) =
            virtual_space_state("abcdef\nab\nabcdef", 4, VirtualSpaceMode::On);

        run_action(&mut state, &mut cursors, Action::MoveDown);
        assert_eq!(cursors.primary().position, 9, "clipped to line content end");
        assert_eq!(cursors.primary().sticky_column, Some(4));
        assert_eq!(
            cursor_virtual_columns(VirtualSpaceMode::On, &state.buffer, cursors.primary()),
            2,
            "cursor is 2 columns past the short line's end"
        );

        run_action(&mut state, &mut cursors, Action::MoveDown);
        assert_eq!(
            cursors.primary().position,
            10 + 4,
            "goal column restored on the longer line"
        );
    }

    #[test]
    fn test_move_line_up_without_trailing_newline() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "A\nB".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: 2, // "B"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "B\nA");
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_move_line_down_without_trailing_newline() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "A\nB".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: 0, // "A"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "B\nA");
        assert_eq!(cursors.primary().position, 2);
    }

    #[test]
    fn test_move_line_up_first_line_noop() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "A\nB".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert!(events.is_empty());
        assert_eq!(state.buffer.to_string().unwrap(), "A\nB");
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_move_line_down_last_line_noop() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "A\nB".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: 2, // "B"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert!(events.is_empty());
        assert_eq!(state.buffer.to_string().unwrap(), "A\nB");
        assert_eq!(cursors.primary().position, 2);
    }

    #[test]
    fn test_move_line_up_multi_cursor_separate_lines() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "A\nB\nC\nD".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: 2, // "B"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        state.apply(
            &mut cursors,
            &Event::AddCursor {
                sticky_column: None,
                position: 6, // "D"
                cursor_id: CursorId(1),
                anchor: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "B\nA\nD\nC");
        assert_eq!(cursors.get(CursorId(0)).unwrap().position, 0);
        assert_eq!(cursors.get(CursorId(1)).unwrap().position, 4);
    }

    #[test]
    fn test_move_line_up_large_file_unloaded_chunks() {
        use crate::model::buffer::TextBuffer;
        use std::fs;
        use tempfile::tempdir;

        let temp_dir = tempdir().unwrap();
        let test_file = temp_dir.path().join("move_line_up_large_file.txt");

        let mut content = String::new();
        for i in 0..200 {
            content.push_str(&format!("Line {i:04}\n"));
        }
        fs::write(&test_file, &content).unwrap();

        let large_file_threshold = 500;
        let buffer =
            TextBuffer::load_from_file(&test_file, large_file_threshold, test_fs()).unwrap();

        let mut state = EditorState::new(80, 24, large_file_threshold, test_fs());
        let mut cursors = Cursors::new();
        state.buffer = buffer;

        let line_len = "Line 0000\n".len();
        let target_line = 120usize;
        let target_start = line_len * target_line;

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: target_start,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        let line_119_start = line_len * (target_line - 1);
        let line_120_start = line_len * target_line;
        let line_119 = state.get_text_range(line_119_start, line_119_start + line_len);
        let line_120 = state.get_text_range(line_120_start, line_120_start + line_len);

        assert_eq!(line_119, "Line 0120\n");
        assert_eq!(line_120, "Line 0119\n");
    }

    #[test]
    fn test_move_line_down_large_file_selection_block() {
        use crate::model::buffer::TextBuffer;
        use std::fs;
        use tempfile::tempdir;

        let temp_dir = tempdir().unwrap();
        let test_file = temp_dir.path().join("move_line_down_large_file.txt");

        let mut content = String::new();
        for i in 0..200 {
            content.push_str(&format!("Line {i:04}\n"));
        }
        fs::write(&test_file, &content).unwrap();

        let large_file_threshold = 500;
        let buffer =
            TextBuffer::load_from_file(&test_file, large_file_threshold, test_fs()).unwrap();

        let mut state = EditorState::new(80, 24, large_file_threshold, test_fs());
        let mut cursors = Cursors::new();
        state.buffer = buffer;

        let line_len = "Line 0000\n".len();
        let start_line = 50usize;
        let end_line_exclusive = 53usize; // selects lines 50..=52
        let selection_start = line_len * start_line;
        let selection_end = line_len * end_line_exclusive;

        let pos = cursors.primary().position;
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: pos,
                new_position: selection_end,
                old_anchor: None,
                new_anchor: Some(selection_start),
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        let line_50 = state.get_text_range(selection_start, selection_start + line_len);
        let line_51 =
            state.get_text_range(selection_start + line_len, selection_start + line_len * 2);
        let line_52 = state.get_text_range(
            selection_start + line_len * 2,
            selection_start + line_len * 3,
        );
        let line_53 = state.get_text_range(
            selection_start + line_len * 3,
            selection_start + line_len * 4,
        );

        assert_eq!(line_50, "Line 0053\n");
        assert_eq!(line_51, "Line 0050\n");
        assert_eq!(line_52, "Line 0051\n");
        assert_eq!(line_53, "Line 0052\n");
    }

    #[test]
    fn test_move_up_basic() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert three lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Line1\nLine2\nLine3".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Cursor is at end (position 17)
        // Text structure: "Line1\nLine2\nLine3"
        // Positions: 0-4 (Line1), 5 (\n), 6-10 (Line2), 11 (\n), 12-16 (Line3)
        assert_eq!(cursors.primary().position, 17);
        assert_eq!(state.buffer.to_string().unwrap(), "Line1\nLine2\nLine3");

        // Move up - cursor is at end of Line3 (position 17, column 5)
        // Should go to end of Line2 (position 11, which is the newline, BUT we want column 5 which is position 11)
        // Wait, Line2 has content "Line2" (5 chars), so column 5 is position 6+5=11 (the newline)
        // This is technically correct but weird - we're on the newline
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            // The current behavior puts us at position 11 (the newline after Line2)
            // This happens because Line2 without newline has length 5, and we preserve column 5
            // Position 6 (start of Line2) + 5 = 11 (the newline)
            assert_eq!(
                *new_position, 11,
                "Cursor should move to column 5 of Line2 (which is the newline)"
            );
        } else {
            panic!("Expected MoveCursor event");
        }

        state.apply(&mut cursors, &events[0]);

        // Move up again - from position 11 (newline after Line2)
        // Current line is Line2 (starts at 6), column is 11-6=5
        // Previous line is Line1 (starts at 0), content "Line1" has length 5
        // So we go to position 0 + min(5, 5) = 5 (the newline after Line1)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(
                *new_position, 5,
                "Cursor should move to column 5 of Line1 (the newline)"
            );
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    #[test]
    fn test_move_down_preserves_column() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert lines with different lengths
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "12345\n123\n12345".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to position 3 (column 3 of first line)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 15,
                new_position: 3,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(cursors.primary().position, 3);

        // Move down - should go to position 9 (column 3 of second line, which is end of "123")
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor {
            new_position,
            new_sticky_column,
            ..
        } = &events[0]
        {
            assert_eq!(
                *new_position, 9,
                "Cursor should move to end of shorter line"
            );
            assert_eq!(
                *new_sticky_column,
                Some(3),
                "Sticky column should preserve original column"
            );
        } else {
            panic!("Expected MoveCursor event");
        }

        state.apply(&mut cursors, &events[0]);

        // Move down again - should go to position 13 (column 3 of third line)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor {
            new_position,
            new_sticky_column,
            ..
        } = &events[0]
        {
            assert_eq!(*new_position, 13, "Cursor should move back to column 3");
            assert_eq!(
                *new_sticky_column,
                Some(3),
                "Sticky column should be preserved"
            );
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    #[test]
    fn test_move_up_preserves_column() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert lines with different lengths
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "12345\n123\n12345".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to position 13 (column 3 of third line)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 15,
                new_position: 13,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(cursors.primary().position, 13);

        // Move up - should go to position 9 (column 3 of second line, which is end of "123")
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor {
            new_position,
            new_sticky_column,
            ..
        } = &events[0]
        {
            assert_eq!(
                *new_position, 9,
                "Cursor should move to end of shorter line"
            );
            assert_eq!(
                *new_sticky_column,
                Some(3),
                "Sticky column should preserve original column"
            );
        } else {
            panic!("Expected MoveCursor event");
        }

        state.apply(&mut cursors, &events[0]);

        // Move up again - should go to position 3 (column 3 of first line)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor {
            new_position,
            new_sticky_column,
            ..
        } = &events[0]
        {
            assert_eq!(*new_position, 3, "Cursor should move back to column 3");
            assert_eq!(
                *new_sticky_column,
                Some(3),
                "Sticky column should be preserved"
            );
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    #[test]
    fn test_move_down_at_line_start() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert two lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "First\nSecond".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to start (position 0)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 12,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Move down - should go to position 6 (start of second line)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(*new_position, 6, "Cursor should move to start of next line");
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    #[test]
    fn test_move_up_at_line_start() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert two lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "First\nSecond".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to start of second line (position 6)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 12,
                new_position: 6,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Move up - should go to position 0 (start of first line)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1);

        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(
                *new_position, 0,
                "Cursor should move to start of previous line"
            );
        } else {
            panic!("Expected MoveCursor event");
        }
    }

    #[test]
    fn test_move_down_with_empty_lines() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert lines with empty line in middle
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Line1\n\nLine3".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to start
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 12,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Move down - should go to position 6 (empty line)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(*new_position, 6, "Cursor should move to empty line");
        }

        state.apply(&mut cursors, &events[0]);

        // Move down again - should go to position 7 (start of Line3)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        if let Event::MoveCursor { new_position, .. } = &events[0] {
            assert_eq!(*new_position, 7, "Cursor should move to Line3");
        }
    }

    #[test]
    fn test_column_calculation_doesnt_underflow() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert a single line
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Hello".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Set cursor at end (position 5)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 5,
                new_position: 5,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Up with no previous line: the column arithmetic still has to hold at
        // the edge. The move goes as far up as there is — the line's start.
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1, "Up at the first line still answers");
        let Event::MoveCursor { new_position, .. } = &events[0] else {
            panic!("expected a cursor move, got {:?}", events[0]);
        };
        assert_eq!(
            *new_position, 0,
            "Up on the only line rests at its start, without underflowing"
        );

        // And having landed there, Down is at the end of the only line, so
        // there is nowhere left for it to go.
        state.apply(&mut cursors, &events[0]);
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(events.len(), 1, "Down crosses the only line");
        let Event::MoveCursor { new_position, .. } = &events[0] else {
            panic!("expected a cursor move, got {:?}", events[0]);
        };
        assert_eq!(*new_position, 5, "Down on the only line rests at its end");

        // Once there, it has nowhere to go and says nothing.
        state.apply(&mut cursors, &events[0]);
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        assert_eq!(
            events.len(),
            0,
            "Should not generate event when already at the last line's end"
        );
    }

    #[test]
    fn test_line_iterator_positioning_for_cursor_movement() {
        // This test verifies the behavior of line_iterator when positioning at different offsets
        // to understand how column calculation works
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "Line1\nLine2\nLine3".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // First, let's verify what offset_to_position returns for key positions
        // Text structure: "Line1\nLine2\nLine3"
        // Positions: 0-4 (Line1), 5 (\n), 6-10 (Line2), 11 (\n), 12-16 (Line3), 17 (end)

        // Position 11 is the newline after "Line2"
        if let Some(pos) = state.buffer.offset_to_position(11) {
            println!(
                "offset_to_position(11) = line={}, column={}",
                pos.line, pos.column
            );
            // The newline is the 6th character of line 1 (0-indexed): "Line2\n"
            // So column should be 5 (0-indexed)
        }

        // Position 17 is after "Line3"
        if let Some(pos) = state.buffer.offset_to_position(17) {
            println!(
                "offset_to_position(17) = line={}, column={}",
                pos.line, pos.column
            );
            // This is the 6th character of line 2 (after "Line3")
            // So column should be 5
        }

        // Test 1: Position at end of Line3 (position 17)
        // line_iterator(17) should position at start of Line3 (position 12)
        let iter = state.buffer.line_iterator(17, 80);
        assert_eq!(
            iter.current_position(),
            12,
            "Iterator at position 17 should be at line start 12"
        );

        // Test 2: Position in middle of Line2 (position 9, which is 'n' in "Line2")
        let iter = state.buffer.line_iterator(9, 80);
        assert_eq!(
            iter.current_position(),
            6,
            "Iterator at position 9 should be at line start 6"
        );

        // Test 3: Position at newline after Line2 (position 11)
        let iter = state.buffer.line_iterator(11, 80);
        assert_eq!(
            iter.current_position(),
            6,
            "Iterator at position 11 (newline) should be at line start 6"
        );

        // Test 4: Position at start of Line2 (position 6)
        let iter = state.buffer.line_iterator(6, 80);
        assert_eq!(
            iter.current_position(),
            6,
            "Iterator at position 6 should stay at 6"
        );
    }

    #[test]
    fn test_move_line_end_positioning() {
        // Test where MoveLineEnd actually puts the cursor
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "HelloNew Line\nWorld!".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Start at position 0
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 20,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Move to line end
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineEnd,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            println!("MoveLineEnd event: {:?}", event);
            state.apply(&mut cursors, &event);
        }

        println!(
            "After MoveLineEnd: cursor at {}",
            cursors.primary().position
        );
        // "HelloNew Line\n" - the visible part is 13 chars (0-12)
        // MoveLineEnd should put cursor at position 13 (after the visible text, before/on the newline)
        assert_eq!(
            cursors.primary().position,
            13,
            "MoveLineEnd should position at end of visible text"
        );
    }

    #[test]
    fn test_move_line_start_from_eof() {
        // Test MoveLineStart when cursor is at EOF (beyond last character)
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "HelloNew Line\nWorld!".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Cursor is at EOF (position 20)
        assert_eq!(cursors.primary().position, 20);
        println!("Starting at EOF: position 20");

        // Check what line_iterator does at EOF
        let iter = state.buffer.line_iterator(20, 80);
        println!(
            "line_iterator(20).current_position() = {}",
            iter.current_position()
        );

        // Move to line start
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineStart,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            println!("MoveLineStart event from EOF: {:?}", event);
            state.apply(&mut cursors, &event);
        }

        println!(
            "After MoveLineStart from EOF: cursor at {}",
            cursors.primary().position
        );
        // Should move to position 14 (start of "World!" line)
        assert_eq!(
            cursors.primary().position,
            14,
            "MoveLineStart from EOF should go to start of last line"
        );
    }

    #[test]
    fn test_move_up_with_unloaded_chunks() {
        // Test MoveUp when the chunk containing the cursor hasn't been loaded yet
        // This simulates large file behavior where not all chunks are in memory
        use crate::model::buffer::TextBuffer;
        use std::fs;

        // Create a temp file with multiple lines
        let temp_dir = std::env::temp_dir();
        let test_file = temp_dir.join("test_large_file_move_up.txt");

        // Write 100 lines to simulate a larger file (each line ~25 bytes)
        let mut content = String::new();
        for i in 0..100 {
            content.push_str(&format!("This is line number {}\n", i));
        }
        fs::write(&test_file, &content).unwrap();

        // Use a VERY SMALL threshold (500 bytes) to force lazy loading behavior
        // This ensures chunks won't all be loaded at once
        let large_file_threshold = 500;
        let buffer =
            TextBuffer::load_from_file(&test_file, large_file_threshold, test_fs()).unwrap();

        // Create editor state with the loaded buffer
        let mut state = EditorState::new(80, 24, large_file_threshold, test_fs());
        let mut cursors = Cursors::new();
        state.buffer = buffer;

        // Move cursor to near the end (line 90)
        let target_line_start: usize = content.lines().take(90).map(|l| l.len() + 1).sum();
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 0,
                new_position: target_line_start,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        println!(
            "Cursor at line 90, position: {}",
            cursors.primary().position
        );

        // Try to move up - this should work even if chunks aren't loaded
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        println!("MoveUp events: {:?}", events);

        assert!(
            !events.is_empty(),
            "MoveUp should generate events even with unloaded chunks"
        );

        for event in events {
            state.apply(&mut cursors, &event);
        }

        println!("After MoveUp: cursor at {}", cursors.primary().position);
        assert!(
            cursors.primary().position < target_line_start,
            "Cursor should have moved up"
        );

        // Clean up
        fs::remove_file(&test_file).ok();
    }

    #[test]
    fn test_move_down_from_newline_position() {
        // Test moving down when cursor is ON a newline character
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "HelloNew Line\nWorld!"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "HelloNew Line\nWorld!".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Text structure: "HelloNew Line\nWorld!"
        // Positions: 0-12 (HelloNew Line), 13 (\n), 14-19 (World!)
        assert_eq!(state.buffer.to_string().unwrap(), "HelloNew Line\nWorld!");

        // Move cursor to position 13 (the newline after "HelloNew Line")
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 20,
                new_position: 13,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(cursors.primary().position, 13);
        println!("Starting position: 13 (on the newline)");

        // line_iterator(13) should position at...?
        let iter = state.buffer.line_iterator(13, 80);
        println!(
            "line_iterator(13).current_position() = {}",
            iter.current_position()
        );

        // Move down to second line
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        println!("MoveDown events: {:?}", events);

        if events.is_empty() {
            panic!("MoveDown from position 13 generated no events!");
        }

        for event in events {
            state.apply(&mut cursors, &event);
        }
        println!(
            "After MoveDown from position 13: cursor at {}",
            cursors.primary().position
        );

        // We expect to be at position 14 (start of "World!" line) or somewhere on that line
        // NOT at position 20 (EOF)
        assert!(
            cursors.primary().position >= 14 && cursors.primary().position <= 20,
            "After MoveDown from newline, cursor should be on the next line, not at EOF"
        );
    }

    #[test]
    fn test_move_down_then_home_backspace() {
        // Reproduce the e2e test failure scenario
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "HelloNew Line\nWorld!"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "HelloNew Line\nWorld!".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Text structure: "HelloNew Line\nWorld!"
        // Positions: 0-12 (HelloNew Line), 13 (\n), 14-19 (World!)
        assert_eq!(state.buffer.to_string().unwrap(), "HelloNew Line\nWorld!");
        assert_eq!(cursors.primary().position, 20); // End of text

        // Move up to first line
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveUp,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }
        println!("After MoveUp: cursor at {}", cursors.primary().position);

        // Move to end of first line
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineEnd,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }
        assert_eq!(
            cursors.primary().position,
            13,
            "Should be at end of first line (position 13, the newline)"
        );

        // Move down to second line
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveDown,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }
        println!("After MoveDown: cursor at {}", cursors.primary().position);

        // Move to start of line (Home)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::MoveLineStart,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }
        println!("After Home: cursor at {}", cursors.primary().position);
        assert_eq!(
            cursors.primary().position,
            14,
            "Should be at start of second line (position 14)"
        );

        // Delete backward (should delete the newline)
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events.iter() {
            println!("Event: {:?}", event);
            state.apply(&mut cursors, event);
        }

        println!(
            "After backspace: buffer = {:?}",
            state.buffer.to_string().unwrap()
        );
        println!("After backspace: cursor at {}", cursors.primary().position);
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "HelloNew LineWorld!",
            "Lines should be joined"
        );
        assert_eq!(
            cursors.primary().position,
            13,
            "Cursor should be at join point"
        );
    }

    #[test]
    fn test_bracket_auto_close_parenthesis() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Cursor is at position 0 initially
        assert_eq!(cursors.primary().position, 0);

        // Insert opening parenthesis with auto_indent=true
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        println!("Events: {:?}", events);

        // Should have Insert event for "()" and MoveCursor to position between them
        assert_eq!(events.len(), 2, "Should have Insert and MoveCursor events");

        // Apply events
        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "()");
        assert_eq!(
            cursors.primary().position,
            1,
            "Cursor should be between brackets"
        );
    }

    #[test]
    fn test_bracket_auto_close_curly_brace() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert opening curly brace with auto_indent=true
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('{'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "{}");
        assert_eq!(
            cursors.primary().position,
            1,
            "Cursor should be between braces"
        );
    }

    #[test]
    fn test_bracket_auto_close_square_bracket() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert opening square bracket
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('['),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "[]");
        assert_eq!(cursors.primary().position, 1);
    }

    #[test]
    fn test_bracket_auto_close_double_quote() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        state.language = "rust".to_string();

        // Insert double quote
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('"'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "\"\"");
        assert_eq!(cursors.primary().position, 1);
    }

    #[test]
    fn test_bracket_auto_close_disabled_when_auto_indent_false() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert opening parenthesis with auto_indent=false
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Should only insert the opening character, no auto-close
        assert_eq!(state.buffer.to_string().unwrap(), "(");
        assert_eq!(cursors.primary().position, 1);
    }

    #[test]
    fn test_bracket_auto_close_not_before_alphanumeric() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "abc"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "abc".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor to start
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 3,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Insert opening parenthesis before 'abc'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Should NOT auto-close because 'a' is alphanumeric
        assert_eq!(state.buffer.to_string().unwrap(), "(abc");
        assert_eq!(cursors.primary().position, 1);
    }

    #[test]
    fn test_bracket_auto_close_multiple_cursors() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert some text
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "foo\nbar".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Add a second cursor
        state.apply(
            &mut cursors,
            &Event::AddCursor {
                sticky_column: None,
                position: 0,
                cursor_id: CursorId(1),
                anchor: None,
            },
        );

        // Move both cursors to end of their respective lines
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 7,
                new_position: 7, // end of "bar"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(1),
                old_position: 0,
                new_position: 3, // end of "foo"
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Insert opening parenthesis at both cursors
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Both cursors should have auto-closed brackets
        assert_eq!(state.buffer.to_string().unwrap(), "foo()\nbar()");
    }

    #[test]
    fn test_bracket_auto_close_multiple_cursors_with_skip_over() {
        // Test case: type 'foo()' with multiple cursors - the closing paren should skip over
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Start with two empty lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "\n".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Primary cursor at position 0 (start of first line)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 1,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Add a second cursor at position 1 (start of second line)
        state.apply(
            &mut cursors,
            &Event::AddCursor {
                sticky_column: None,
                position: 1,
                cursor_id: CursorId(1),
                anchor: None,
            },
        );

        // Type 'f'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('f'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Type 'o'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('o'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Type 'o'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('o'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Verify we have "foo\nfoo" before typing '('
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo\nfoo",
            "Before typing '(' we should have just 'foo' on each line"
        );

        // Type '(' - should auto-close to '()'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Verify auto-close happened: we typed '(' but got '()' on each line
        // This confirms the auto-close feature is working with multiple cursors
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo()\nfoo()",
            "Auto-close should add closing paren: typing '(' should produce '()'"
        );

        // Verify cursors are positioned between ( and ) for skip-over to work
        // Buffer is "foo()\nfoo()" - positions: f(0)o(1)o(2)((3))(4)\n(5)f(6)o(7)o(8)((9))(10)
        // After auto-close, cursor should be at position 4 (after '(' at 3, before ')' at 4)
        // and at position 10 (after '(' at 9, before ')' at 10)
        let cursor_positions: Vec<_> = cursors.iter().map(|(_, c)| c.position).collect();
        assert!(
            cursor_positions.contains(&4) && cursor_positions.contains(&10),
            "Cursors should be between parens at positions 4 and 10, got: {:?}",
            cursor_positions
        );

        // Type ')' - should skip over the existing ')', not add another
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar(')'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Should still be "foo()\nfoo()" - the ')' should have skipped over, not doubled
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo()\nfoo()",
            "Closing paren should skip over existing paren, not create 'foo())'"
        );
    }

    #[test]
    fn test_bracket_auto_close_three_cursors_with_skip_over() {
        // Test case: type 'foo()' with THREE cursors - the closing paren should skip over
        // This tests the bug where skip-over fails with 3+ cursors
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Start with three empty lines
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "\n\n".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Primary cursor at position 0 (start of first line)
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 0,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Add a second cursor at position 1 (start of second line)
        state.apply(
            &mut cursors,
            &Event::AddCursor {
                sticky_column: None,
                position: 1,
                cursor_id: CursorId(1),
                anchor: None,
            },
        );

        // Add a third cursor at position 2 (start of third line)
        state.apply(
            &mut cursors,
            &Event::AddCursor {
                sticky_column: None,
                position: 2,
                cursor_id: CursorId(2),
                anchor: None,
            },
        );

        // Type 'foo'
        for ch in ['f', 'o', 'o'] {
            let events = action_to_events(
                &mut state,
                &mut cursors,
                Action::InsertChar(ch),
                4,
                true,
                true,
                true,
                80,
                24,
            )
            .unwrap();
            for event in events {
                state.apply(&mut cursors, &event);
            }
        }

        // Verify we have "foo\nfoo\nfoo" before typing '('
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo\nfoo\nfoo",
            "Before typing '(' we should have 'foo' on each line"
        );

        // Type '(' - should auto-close to '()'
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar('('),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Verify auto-close happened
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo()\nfoo()\nfoo()",
            "Auto-close should add closing paren on all three lines"
        );

        // Verify cursor positions - all should be between ( and )
        let cursor_positions: Vec<_> = cursors.iter().map(|(_, c)| c.position).collect();
        // Buffer is "foo()\nfoo()\nfoo()" - positions:
        // f(0)o(1)o(2)((3))(4)\n(5)f(6)o(7)o(8)((9))(10)\n(11)f(12)o(13)o(14)((15))(16)
        // Cursors should be at 4, 10, 16 (between each ( and ))
        assert!(
            cursor_positions.contains(&4)
                && cursor_positions.contains(&10)
                && cursor_positions.contains(&16),
            "Cursors should be between parens at positions 4, 10, and 16, got: {:?}",
            cursor_positions
        );

        // Type ')' - should skip over the existing ')', not add another
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::InsertChar(')'),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(&mut cursors, &event);
        }

        // Should still be "foo()\nfoo()\nfoo()" - the ')' should have skipped over
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "foo()\nfoo()\nfoo()",
            "Closing paren should skip over existing paren on ALL THREE lines"
        );
    }

    #[test]
    fn test_auto_pair_deletion_parenthesis() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "()"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "()".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor between the brackets
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 1,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        assert_eq!(state.buffer.to_string().unwrap(), "()");
        assert_eq!(cursors.primary().position, 1);

        // Delete backward with auto_indent=true - should delete both characters
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "");
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_auto_pair_deletion_curly_brace() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "{}"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "{}".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor between the braces
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 1,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Delete backward - should delete both
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "");
    }

    #[test]
    fn test_auto_pair_deletion_double_quote() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert empty string literal
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "\"\"".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor between the quotes
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 1,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Delete backward - should delete both quotes
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "");
    }

    #[test]
    fn test_auto_pair_deletion_disabled_when_auto_indent_false() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "()"
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "()".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor between the brackets
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 1,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Delete backward with auto_indent=false - should only delete opening bracket
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            false,
            false,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), ")");
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_auto_pair_deletion_not_matching() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "(]" - not a matching pair
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "(]".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor between
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 2,
                new_position: 1,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Delete backward - should only delete opening bracket since they don't match
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "]");
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_auto_pair_deletion_with_content() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();

        // Insert "(abc)" - has content between brackets
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "(abc)".to_string().into(),
                cursor_id: CursorId(0),
            },
        );

        // Move cursor after 'a'
        state.apply(
            &mut cursors,
            &Event::MoveCursor {
                cursor_id: CursorId(0),
                old_position: 5,
                new_position: 2,
                old_anchor: None,
                new_anchor: None,
                old_sticky_column: None,
                new_sticky_column: None,
            },
        );

        // Delete backward - should only delete 'a', not both brackets
        let events = action_to_events(
            &mut state,
            &mut cursors,
            Action::DeleteBackward,
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();

        for event in events {
            state.apply(&mut cursors, &event);
        }

        assert_eq!(state.buffer.to_string().unwrap(), "(bc)");
    }

    fn state_with(text: &str) -> EditorState {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.to_string().into(),
                cursor_id: CursorId(0),
            },
        );
        state
    }

    #[test]
    fn blank_prefix_finds_line_start_after_newline() {
        let mut state = state_with("abc\n    ");
        assert_eq!(line_start_and_blank_prefix(&mut state, 8), (4, true));
    }

    #[test]
    fn blank_prefix_is_false_with_text_before_cursor() {
        let mut state = state_with("abc\nfoo ");
        assert_eq!(line_start_and_blank_prefix(&mut state, 8), (4, false));
    }

    #[test]
    fn blank_prefix_at_buffer_start() {
        let mut state = state_with("hello");
        assert_eq!(line_start_and_blank_prefix(&mut state, 0), (0, true));
        assert_eq!(line_start_and_blank_prefix(&mut state, 5), (0, false));
    }

    /// The scan reads in blocks, so a line longer than one block has to keep
    /// walking back — and has to carry the "blank so far" answer across the
    /// block boundary rather than resetting it.
    #[test]
    fn blank_prefix_spans_multiple_scan_blocks() {
        let indent = " ".repeat(10_000);
        let mut state = state_with(&format!("first\n{indent}"));
        assert_eq!(
            line_start_and_blank_prefix(&mut state, 6 + indent.len()),
            (6, true)
        );

        let mut long_line = " ".repeat(10_000);
        long_line.push('x');
        long_line.push_str(&" ".repeat(10_000));
        let mut state = state_with(&format!("first\n{long_line}"));
        assert_eq!(
            line_start_and_blank_prefix(&mut state, 6 + long_line.len()),
            (6, false)
        );
    }

    /// A file that is one enormous line: the line start is byte 0 no matter
    /// how far right the cursor sits.
    #[test]
    fn blank_prefix_on_single_line_file() {
        let text = "x".repeat(200_000);
        let mut state = state_with(&text);
        assert_eq!(
            line_start_and_blank_prefix(&mut state, text.len()),
            (0, false)
        );
    }

    // ========================================================================
    // Issue #2582: electric keyword dedent — typing the character that
    // completes a dedent trigger (`else:`, custom `CLOSE`, …) re-indents the
    // line one level shallower, the way `}` already does. Cursor sits at end
    // of the typed prefix (where real typing happens).
    // ========================================================================

    /// Python-highlighted state with `text` inserted and the cursor at its end.
    fn python_state_with(text: &str) -> (EditorState, Cursors) {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let registry = crate::primitives::grammar::GrammarRegistry::load(
            &crate::primitives::grammar::LocalGrammarLoader::embedded_only(),
        );
        state.set_language_from_name("test.py", &registry);
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.to_string().into(),
                cursor_id: CursorId(0),
            },
        );
        (state, cursors)
    }

    /// Type one character through the real InsertChar action (auto-indent on).
    fn type_char(state: &mut EditorState, cursors: &mut Cursors, ch: char) {
        let events = action_to_events(
            state,
            cursors,
            Action::InsertChar(ch),
            4,
            true,
            true,
            true,
            80,
            24,
        )
        .unwrap();
        for event in events {
            state.apply(cursors, &event);
        }
    }

    #[test]
    fn test_typing_else_colon_dedents_python_line() {
        // Canonical #2582 case: `if a:` / body / typing `else:` on a line that
        // inherited the body indent. The bare keyword must NOT move the line
        // (it could still grow into an identifier such as `elsewhere`); the
        // statement-final `:` completes the trigger and re-indents the line to
        // column 0 — VS Code / ms-python behavior.
        let (mut state, mut cursors) = python_state_with("if a:\n    x = 1\n    els");
        type_char(&mut state, &mut cursors, 'e');
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "if a:\n    x = 1\n    else",
            "the bare keyword must not dedent — the statement is incomplete"
        );
        type_char(&mut state, &mut cursors, ':');
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "if a:\n    x = 1\nelse:",
            "the `:` completing the statement must dedent the line"
        );
        assert_eq!(cursors.primary().position, state.buffer.len());
    }

    #[test]
    fn test_typing_elif_condition_dedents_at_colon() {
        // A condition-carrying trigger: `elif x > 0` stays put while typed and
        // dedents exactly at the `:` keystroke.
        let (mut state, mut cursors) = python_state_with("if a:\n    x = 1\n    elif x > 0");
        type_char(&mut state, &mut cursors, ':');
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "if a:\n    x = 1\nelif x > 0:"
        );
        assert_eq!(cursors.primary().position, state.buffer.len());
    }

    #[test]
    fn test_typing_elsewhere_never_dedents() {
        // An identifier that merely starts with the keyword must never fire —
        // neither while typed nor when a `:` follows (annotation-style).
        let (mut state, mut cursors) = python_state_with("if a:\n    x = 1\n    els");
        for ch in "ewhere:".chars() {
            type_char(&mut state, &mut cursors, ch);
        }
        assert_eq!(
            state.buffer.to_string().unwrap(),
            "if a:\n    x = 1\n    elsewhere:"
        );
    }

    #[test]
    fn test_typing_else_mid_line_does_not_reindent() {
        // The trigger appearing mid-line (here as part of an expression) must
        // never re-indent the line, even once its `:` is typed.
        let (mut state, mut cursors) = python_state_with("if a:\n    x = els");
        type_char(&mut state, &mut cursors, 'e');
        type_char(&mut state, &mut cursors, ':');
        assert_eq!(state.buffer.to_string().unwrap(), "if a:\n    x = else:");
    }

    #[test]
    fn test_typing_case_directly_under_match_keeps_indent() {
        // `case _:` typed as the first body line under `match x:` belongs
        // inside the block — the completing `:` must not pull it out to the
        // header's level.
        let (mut state, mut cursors) = python_state_with("match x:\n    case _");
        type_char(&mut state, &mut cursors, ':');
        assert_eq!(state.buffer.to_string().unwrap(), "match x:\n    case _:");
    }

    #[test]
    fn test_typing_else_on_manually_dedented_line_is_noop() {
        // The user already dedented the line to (or past) the target: typing
        // the trigger must leave their indent alone.
        let (mut state, mut cursors) = python_state_with("if a:\n    x = 1\nelse");
        type_char(&mut state, &mut cursors, ':');
        assert_eq!(state.buffer.to_string().unwrap(), "if a:\n    x = 1\nelse:");
    }

    /// The capped line searches answer as the uncapped ones do when the line
    /// is within reach, `None` when it is not, and put a CRLF line's end on
    /// its `\r` — also for a position between the `\r` and the `\n`.
    #[test]
    fn logical_line_within_cap() {
        let mut buffer = Buffer::from_bytes(b"ab\r\ncdef\r\ngh".to_vec(), test_fs());
        // "cdef" spans 4..8, its CRLF 8..10; "gh" (no terminator) 10..12.
        assert_eq!(logical_line_start_within(&mut buffer, 6, 8), Some(4));
        assert_eq!(logical_line_end_within(&mut buffer, 6, 8), Some((8, 10)));
        assert_eq!(logical_line_start_within(&mut buffer, 6, 1), None);
        assert_eq!(logical_line_end_within(&mut buffer, 6, 1), None);
        // The last line: reaching the buffer's end is an answer.
        assert_eq!(logical_line_end_within(&mut buffer, 11, 1), Some((12, 12)));
        assert_eq!(logical_line_end_within(&mut buffer, 12, 0), Some((12, 12)));
        // Between `\r` and `\n`: the line still ends on the `\r`.
        assert_eq!(logical_line_end_within(&mut buffer, 9, 8), Some((8, 10)));
        assert_eq!(logical_line_end(&mut buffer, 9), 8);
        assert_eq!(logical_line_end(&mut buffer, 0), 2);
        assert_eq!(logical_line_start(&mut buffer, 11), 10);
    }

    /// `rebase_moves_onto_edits` shifts a move (target and anchor) by the
    /// net length of the other cursors' edits below where its cursor was,
    /// among the events it is told to count, and leaves alone a move whose
    /// cursor has an insert at that position (the applier shifts that one).
    #[test]
    fn rebase_moves_onto_edits_counts_other_cursors_edits_below() {
        let mv = |id: usize, old: usize, new: usize, anchor: Option<usize>| Event::MoveCursor {
            cursor_id: CursorId(id),
            old_position: old,
            new_position: new,
            old_anchor: None,
            new_anchor: anchor,
            old_sticky_column: None,
            new_sticky_column: None,
        };
        let ins = |id: usize, at: usize, text: &str| Event::Insert {
            position: at,
            text: text.to_string().into(),
            cursor_id: CursorId(id),
        };
        let del = |id: usize, range: Range<usize>| Event::Delete {
            deleted_text: "x".repeat(range.len()).into(),
            range,
            cursor_id: CursorId(id),
        };
        let target = |e: &Event| match e {
            Event::MoveCursor {
                new_position,
                new_anchor,
                ..
            } => (*new_position, *new_anchor),
            _ => unreachable!(),
        };

        let mut events = vec![
            // The edits counted: cursor 1's, below cursor 2 and 3.
            ins(1, 2, "abc"),
            del(1, 5..6),
            // Cursor 2's own edit and an edit past its origin: not counted.
            ins(2, 8, "zz"),
            ins(3, 40, "qqqq"),
            // The moves.
            mv(2, 20, 21, Some(19)),
            mv(3, 30, 31, None),
            mv(4, 50, 50, None),
            // Outside the counted range: not an edit to rebase onto.
            ins(5, 0, "nope"),
            ins(4, 50, "!"),
        ];
        rebase_moves_onto_edits(&mut events, 0..4, 4..7, |_, old| old);
        assert_eq!(target(&events[4]), (23, Some(21)), "+3 -1 below 20");
        assert_eq!(target(&events[5]), (35, None), "+3 -1 +2 below 30");
        assert_eq!(
            target(&events[6]),
            (50, None),
            "an insert at the cursor's own position: the applier shifts it"
        );

        // The origin is the caller's: keyed on 10 rather than the move's
        // `old_position`, only the edits below 10 count.
        let mut events = vec![ins(1, 2, "abc"), ins(1, 12, "zz"), mv(2, 30, 31, None)];
        rebase_moves_onto_edits(&mut events, 0..2, 2..3, |_, _| 10);
        assert_eq!(target(&events[2]), (34, None));
    }

    /// `line_end_moves` takes each cursor to its logical line's end and
    /// drops its selection, even one kept by a mark (`deselect_on_move`
    /// off); a cursor already there with no selection gets no move.
    #[test]
    fn line_end_moves_go_to_line_end_and_drop_selections() {
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: "one\r\ntwo\r\nthree".to_string().into(),
                cursor_id: CursorId(0),
            },
        );
        // "one" 0..3, "two" 5..8, "three" 10..15.
        let mut marked = Cursor::with_selection(5, 6);
        marked.deselect_on_move = false;
        let mut cursors = Cursors::new();
        cursors.primary_mut().position = 1;
        let marked = cursors.add(marked);
        let at_end = cursors.add(Cursor::new(15));

        let events = line_end_moves(&mut state, &cursors);
        let moves: Vec<_> = events
            .iter()
            .map(|e| match e {
                Event::MoveCursor {
                    cursor_id,
                    new_position,
                    new_anchor,
                    ..
                } => (*cursor_id, *new_position, *new_anchor),
                other => panic!("not a move: {other:?}"),
            })
            .collect();
        assert!(moves.contains(&(CursorId(0), 3, None)), "{moves:?}");
        assert!(moves.contains(&(marked, 8, None)), "{moves:?}");
        assert!(
            moves.iter().all(|(id, _, _)| *id != at_end),
            "no move for a cursor already at its line's end: {moves:?}"
        );
        assert_eq!(moves.len(), 2);
    }
}

#[cfg(test)]
mod property_tests {
    use crate::model::filesystem::StdFileSystem;
    use std::sync::Arc;

    fn test_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
        Arc::new(StdFileSystem)
    }

    use super::*;
    use proptest::prelude::*;

    // Generate text with some newlines
    fn text_with_newlines() -> impl Strategy<Value = Vec<u8>> {
        prop::collection::vec(
            prop_oneof![(b'a'..=b'z').prop_map(|c| c), Just(b'\n'),],
            0..200,
        )
    }

    proptest! {
        /// Test that collect_line_starts returns valid line start positions
        #[test]
        fn prop_collect_line_starts_returns_valid_positions(
            text in text_with_newlines(),
            start_frac in 0.0f64..=1.0,
            end_frac in 0.0f64..=1.0,
        ) {
            if text.is_empty() {
                return Ok(());
            }

            let mut buffer = Buffer::from_bytes(text.clone(), test_fs());
            let buffer_len = buffer.len();

            // Convert fractions to positions, ensuring start <= end
            let start_pos = (start_frac * buffer_len as f64) as usize;
            let end_pos = (end_frac * buffer_len as f64) as usize;
            let (start_pos, end_pos) = if start_pos <= end_pos {
                (start_pos, end_pos)
            } else {
                (end_pos, start_pos)
            };

            let line_starts = collect_line_starts(&mut buffer, start_pos, end_pos, 80);

            // Property 1: All positions should be <= end_pos and <= buffer_len
            for &pos in &line_starts {
                prop_assert!(pos <= end_pos, "Position {} exceeds end_pos {}", pos, end_pos);
                prop_assert!(pos <= buffer_len, "Position {} exceeds buffer_len {}", pos, buffer_len);
            }

            // Property 2: All positions should be valid line starts
            // (either position 0, or the byte before is a newline)
            for &pos in &line_starts {
                if pos == 0 {
                    continue; // Position 0 is always a valid line start
                }
                let prev_byte = buffer.get_text_range_mut(pos - 1, 1).unwrap();
                prop_assert_eq!(
                    prev_byte[0], b'\n',
                    "Position {} is not a valid line start (preceded by {:?})",
                    pos, prev_byte
                );
            }

            // Property 3: Positions should be sorted and have no duplicates
            for window in line_starts.windows(2) {
                prop_assert!(
                    window[0] < window[1],
                    "Positions not strictly increasing: {} >= {}",
                    window[0], window[1]
                );
            }

            // Property 4: Should include all line starts in range
            // Find all actual line starts in the text
            let mut expected_line_starts: Vec<usize> = vec![0];
            for (i, &byte) in text.iter().enumerate() {
                if byte == b'\n' && i < buffer_len {
                    expected_line_starts.push(i + 1);
                }
            }
            // Filter to those in range, considering that we start from the line containing start_pos
            // A line start at exactly end_pos is excluded when end_pos > start_pos (the selection
            // ends at a line boundary, so that line has no selected content)
            let first_line_start = expected_line_starts.iter()
                .filter(|&&pos| pos <= start_pos)
                .max()
                .copied()
                .unwrap_or(0);
            let expected_in_range: Vec<usize> = expected_line_starts.iter()
                .filter(|&&pos| {
                    pos >= first_line_start
                        && (pos < end_pos || (pos == end_pos && pos == start_pos))
                })
                .copied()
                .collect();

            prop_assert_eq!(
                line_starts, expected_in_range,
                "Line starts mismatch for text {:?} with start={} end={}",
                String::from_utf8_lossy(&text), start_pos, end_pos
            );
        }

        /// Test that collect_line_starts handles edge cases correctly
        #[test]
        fn prop_collect_line_starts_edge_cases(
            text in text_with_newlines(),
        ) {
            if text.is_empty() {
                return Ok(());
            }

            let mut buffer = Buffer::from_bytes(text.clone(), test_fs());
            let buffer_len = buffer.len();

            // Edge case 1: start_pos == end_pos (single position range)
            let mid = buffer_len / 2;
            let line_starts = collect_line_starts(&mut buffer, mid, mid, 80);
            // Should return exactly one line start (the line containing mid)
            prop_assert!(line_starts.len() <= 1, "Single position range should have at most 1 line start");

            // Edge case 2: Full buffer range
            let line_starts = collect_line_starts(&mut buffer, 0, buffer_len, 80);
            // Should return at least position 0
            prop_assert!(!line_starts.is_empty(), "Full range should have at least one line start");
            prop_assert_eq!(line_starts[0], 0, "First line start should be 0 for full range starting at 0");

            // Edge case 3: Range at the very end
            if buffer_len > 0 {
                let line_starts = collect_line_starts(&mut buffer, buffer_len - 1, buffer_len, 80);
                // Should return the line start for the last line
                prop_assert!(!line_starts.is_empty(), "End range should have at least one line start");
            }
        }

        /// Test that trailing newlines produce the correct number of line starts
        #[test]
        fn prop_collect_line_starts_trailing_newline(
            prefix in "[a-z]{0,20}",
            num_trailing_newlines in 0usize..5,
        ) {
            let text = format!("{}{}", prefix, "\n".repeat(num_trailing_newlines));
            if text.is_empty() {
                return Ok(());
            }

            let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
            let buffer_len = buffer.len();

            let line_starts = collect_line_starts(&mut buffer, 0, buffer_len, 80);

            // Expected line starts: position 0, then one for each \n.
            // The last \n creates a line start at buffer_len, but since start_pos=0 < end_pos=buffer_len,
            // a line start at exactly end_pos is excluded (no selected content on that line).
            // So the count is: 1 (pos 0) + num_trailing_newlines - 1 (last excluded) = num_trailing_newlines
            // when num_trailing_newlines > 0. When num_trailing_newlines == 0, count is 1 (just pos 0).
            let expected_count = if num_trailing_newlines > 0 {
                num_trailing_newlines
            } else {
                1
            };

            prop_assert_eq!(
                line_starts.len(), expected_count,
                "Text {:?} (len={}) should have {} line starts, got {:?}",
                text, buffer_len, expected_count, line_starts
            );
        }
    }
}
