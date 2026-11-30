//! Where placements are in the emulator's grid.
//!
//! A placement covers a rectangle of cells, and the program's output then
//! scrolls it, inserts and deletes lines around it, sets scroll regions,
//! switches screens and resizes the window — all of which the emulator does
//! to its grid and none of which it reports. So the placement is anchored
//! *in* the grid: every cell it covers gets a marker (`marker_chars`), a
//! run of private-use code points appended to the cell's zero-width
//! characters. The emulator carries a cell's zero-width characters wherever
//! it moves the cell, so the markers on screen (`scan_screen`) find the
//! placement exactly where the text around it went. Any surviving marker
//! locates the whole placement, so text over part of an image leaves it
//! standing, as in kitty; clearing all of its cells removes it, as clearing
//! the screen does in kitty.
//!
//! This is the only part of the graphics code that knows the emulator.

use super::kitty::{GridView, Place};
use super::placeholder::{diacritic_index, PlaceholderCell, PLACEHOLDER};
use super::scrollback::{MarkedCell, RowImages};
use alacritty_terminal::event::EventListener;
use alacritty_terminal::grid::Dimensions;
use alacritty_terminal::index::{Column, Line};
use alacritty_terminal::term::cell::Cell;
use alacritty_terminal::term::{Term, TermMode};
use alacritty_terminal::vte::ansi::Processor;
use std::collections::{HashMap, HashSet};

// ---------------------------------------------------------------------------
// Markers: where a placement is in the grid
// ---------------------------------------------------------------------------

/// Starts a placement marker among a cell's zero-width characters.
pub(crate) const MARK: char = '\u{FFFFD}';
/// Marker fields are 16-bit values offset into plane 16's private use area.
const MARK_BASE: u32 = 0x10_0000;

fn mark_value(v: u32) -> char {
    char::from_u32(MARK_BASE + (v & 0xFFFF)).unwrap_or(MARK)
}

/// The zero-width characters marking a cell as column `dx`, row `dy` of
/// placement `placement`.
pub(crate) fn marker_chars(placement: u32, dx: u16, dy: u16) -> [char; 5] {
    [
        MARK,
        mark_value(placement >> 16),
        mark_value(placement),
        mark_value(u32::from(dx)),
        mark_value(u32::from(dy)),
    ]
}

/// The (placement, column, row) a cell's zero-width characters mark it as.
pub(crate) fn parse_marker(zerowidth: &[char]) -> Option<(u32, u16, u16)> {
    let at = zerowidth.iter().position(|&c| c == MARK)?;
    let mut v = [0u32; 4];
    for (slot, &c) in v.iter_mut().zip(zerowidth.get(at + 1..at + 5)?) {
        *slot = (c as u32).wrapping_sub(MARK_BASE);
        if *slot > 0xFFFF {
            return None;
        }
    }
    Some(((v[0] << 16) | v[1], v[2] as u16, v[3] as u16))
}

/// A cell's zero-width characters without any marker: what is text.
pub(crate) fn without_marker(zerowidth: &[char]) -> &[char] {
    match zerowidth.iter().position(|&c| c == MARK) {
        Some(at) => &zerowidth[..at],
        None => zerowidth,
    }
}

/// Put `place` in the grid at the cursor: move the cursor past it as the
/// protocol says (unless it says not to) and mark the cells it covers.
/// Returns the placement id the cells carry: `place.previous` when the
/// placement it replaces sits exactly there, every cell still marked (they
/// are left as they are), `place.placement` otherwise.
pub(super) fn anchor<L: EventListener>(
    term: &mut Term<L>,
    parser: &mut Processor,
    place: &Place,
) -> u32 {
    let start = term.grid().cursor.point;
    let x0 = start.column.0;
    let rows = i32::from(place.rows);
    let screen_cols = term.columns();
    let top = if place.move_cursor {
        // Down by the image's rows (scrolling as needed) and right by its
        // columns, which leaves the cursor on its last row just past it.
        if rows > 1 {
            let down = "\x1bD".repeat(rows as usize - 1);
            parser.advance(term, down.as_bytes());
        }
        let cursor = &mut term.grid_mut().cursor;
        let col = x0 + usize::from(place.cols);
        if col >= screen_cols {
            cursor.point.column = Column(screen_cols - 1);
            cursor.input_needs_wrap = true;
        } else {
            cursor.point.column = Column(col);
            cursor.input_needs_wrap = false;
        }
        cursor.point.line.0 - (rows - 1)
    } else {
        start.line.0
    };

    let history = term.grid().history_size() as i32;
    let screen_lines = term.screen_lines() as i32;
    let grid = term.grid_mut();
    let on_grid = |line: i32| line >= -history && line < screen_lines;
    let cells = || {
        (0..rows)
            .filter(|&dy| on_grid(top + dy))
            .flat_map(move |dy| {
                (0..usize::from(place.cols))
                    .take_while(move |dx| x0 + dx < screen_cols)
                    .map(move |dx| (Line(top + dy), Column(x0 + dx), dx as u16, dy as u16))
            })
    };
    // Every cell already marked as this cell of the placement it replaces:
    // that one is exactly here, none of it elsewhere, so its id is kept.
    if let Some(previous) = place.previous.filter(|&previous| {
        cells().all(|(line, col, dx, dy)| {
            grid[line][col].zerowidth().and_then(parse_marker) == Some((previous, dx, dy))
        })
    }) {
        return previous;
    }
    for (line, col, dx, dy) in cells() {
        mark_cell(&mut grid[line][col], place.placement, dx, dy);
    }
    place.placement
}

/// Write the marker of column `dx`, row `dy` of placement `placement` into
/// a cell's zero-width characters, replacing any marker it had.
fn mark_cell(cell: &mut Cell, placement: u32, dx: u16, dy: u16) {
    let marker = marker_chars(placement, dx, dy);
    let zerowidth = cell.zerowidth().unwrap_or(&[]);
    let text = without_marker(zerowidth);
    if zerowidth[text.len()..] == marker {
        return;
    }
    // Rebuilt from nothing: the emulator offers no way to drop characters.
    let text = (!text.is_empty()).then(|| text.to_vec());
    let underline = cell.underline_color();
    let link = cell.hyperlink();
    cell.extra = None;
    for c in text.into_iter().flatten().chain(marker) {
        cell.push_zerowidth(c);
    }
    if underline.is_some() {
        cell.set_underline_color(underline);
    }
    if link.is_some() {
        cell.set_hyperlink(link);
    }
}

/// Take the markers out of every cell from column `from` on, scrollback
/// included, before the grid narrows to `from` columns. A marker makes a
/// blank cell count as content, and the emulator's reflow keeps the content
/// past the new width by wrapping it onto a new line: an image's blank
/// right-hand cells would push the text below it down. The placement is
/// still found by the markers left in the columns that remain.
pub(super) fn unmark_from<L: EventListener>(term: &mut Term<L>, from: usize) {
    let columns = term.columns();
    if from >= columns {
        return;
    }
    let history = term.grid().history_size() as i32;
    let screen_lines = term.screen_lines() as i32;
    let grid = term.grid_mut();
    for line in -history..screen_lines {
        let row = &mut grid[Line(line)];
        for col in from..columns {
            let cell = &mut row[Column(col)];
            if cell.zerowidth().and_then(parse_marker).is_some() {
                unmark_cell(cell);
            }
        }
    }
}

/// Remove a cell's marker, keeping the rest of its zero-width characters,
/// its underline color and its hyperlink; with none of them, the cell is
/// left with no extra storage, which is what makes a blank cell empty.
fn unmark_cell(cell: &mut Cell) {
    let text: Vec<char> = cell
        .zerowidth()
        .map(|z| without_marker(z).to_vec())
        .unwrap_or_default();
    let underline = cell.underline_color();
    let link = cell.hyperlink();
    cell.extra = None;
    for c in text {
        cell.push_zerowidth(c);
    }
    if underline.is_some() {
        cell.set_underline_color(underline);
    }
    if link.is_some() {
        cell.set_hyperlink(link);
    }
}

/// The placements marked anywhere in the grid, scrollback included.
pub(super) fn marked_anywhere<L: EventListener>(term: &Term<L>) -> HashSet<u32> {
    let grid = term.grid();
    let history = grid.history_size() as i32;
    let mut alive = HashSet::new();
    for line in -history..term.screen_lines() as i32 {
        let row = &grid[Line(line)];
        for col in 0..term.columns() {
            if let Some((pid, _, _)) = row[Column(col)].zerowidth().and_then(parse_marker) {
                alive.insert(pid);
            }
        }
    }
    alive
}

/// The screen as shown (scrolled back or not): each marked placement's
/// top-left cell, and the program's own placeholder cells in reading order.
pub(super) fn scan_screen<L: EventListener>(
    term: &Term<L>,
) -> (HashMap<u32, (i32, i32)>, Vec<PlaceholderCell>) {
    let grid = term.grid();
    let offset = grid.display_offset() as i32;
    let mut origins = HashMap::new();
    let mut placeholders = Vec::new();
    for row in 0..term.screen_lines() {
        let cells = &grid[Line(row as i32 - offset)];
        for col in 0..term.columns() {
            let cell = &cells[Column(col)];
            if let Some((pid, dx, dy)) = cell.zerowidth().and_then(parse_marker) {
                origins
                    .entry(pid)
                    .or_insert((col as i32 - i32::from(dx), row as i32 - i32::from(dy)));
            }
            if let Some(p) = placeholder_cell(cell, col as u16, row as u16) {
                placeholders.push(p);
            }
        }
    }
    (origins, placeholders)
}

/// The image cells of grid row `line` (screen or history), for the
/// scroll-back view (see [`super::scrollback`]).
pub(super) fn row_images<L: EventListener>(term: &Term<L>, line: Line) -> RowImages {
    let cells = &term.grid()[line];
    let mut images = RowImages::default();
    for col in 0..term.columns() {
        let cell = &cells[Column(col)];
        if let Some((placement, dx, dy)) = cell.zerowidth().and_then(parse_marker) {
            images.marked.push(MarkedCell {
                col: col as u16,
                placement,
                dx,
                dy,
            });
        }
        if let Some(p) = placeholder_cell(cell, col as u16, 0) {
            images.placeholders.push(p);
        }
    }
    images
}

/// A program-written placeholder cell (`U+10EEEE`): its image id from its
/// foreground color (true color, or a 256-color index), its placement id
/// from its underline color, and its diacritics.
fn placeholder_cell(cell: &Cell, col: u16, row: u16) -> Option<PlaceholderCell> {
    use alacritty_terminal::vte::ansi::Color;
    fn id(color: &Color) -> Option<u32> {
        match color {
            Color::Spec(rgb) => {
                Some((u32::from(rgb.r) << 16) | (u32::from(rgb.g) << 8) | u32::from(rgb.b))
            }
            Color::Indexed(i) => Some(u32::from(*i)),
            Color::Named(_) => None,
        }
    }
    if cell.c != PLACEHOLDER {
        return None;
    }
    let image = id(&cell.fg)?;
    let placement = cell.underline_color().as_ref().and_then(id).unwrap_or(0);
    let written = cell.zerowidth().map(without_marker).unwrap_or(&[]);
    let mut marks = [None; 3];
    for (slot, &m) in marks.iter_mut().zip(written) {
        *slot = diacritic_index(m).map(|i| i as u16);
    }
    Some(PlaceholderCell {
        col,
        row,
        image,
        placement,
        marks,
    })
}

/// The emulator's screen as the protocol's state needs to see it.
pub(super) struct GridAt<'a, L: EventListener>(pub &'a Term<L>);

impl<L: EventListener> GridView for GridAt<'_, L> {
    fn cursor(&self) -> (u16, u16) {
        let point = self.0.grid().cursor.point;
        (point.column.0 as u16, point.line.0.max(0) as u16)
    }

    fn alt_screen(&self) -> bool {
        self.0.mode().contains(TermMode::ALT_SCREEN)
    }

    fn origins(&self) -> HashMap<u32, (i32, i32)> {
        let grid = self.0.grid();
        let mut origins = HashMap::new();
        for row in 0..self.0.screen_lines() {
            let cells = &grid[Line(row as i32)];
            for col in 0..self.0.columns() {
                if let Some((pid, dx, dy)) = cells[Column(col)].zerowidth().and_then(parse_marker) {
                    origins
                        .entry(pid)
                        .or_insert((col as i32 - i32::from(dx), row as i32 - i32::from(dy)));
                }
            }
        }
        origins
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn markers_round_trip_after_text_marks() {
        let mut zw = vec!['\u{0301}'];
        zw.extend(marker_chars(0x0012_3456, 7, 300));
        assert_eq!(parse_marker(&zw), Some((0x0012_3456, 7, 300)));
        assert_eq!(without_marker(&zw), ['\u{0301}']);
        assert_eq!(parse_marker(&['\u{0301}']), None);
    }
}
