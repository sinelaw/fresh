//! Images in the scroll-back view.
//!
//! The scroll-back view is not the grid: it is a read-only text buffer
//! loaded from the terminal's backing file, which holds the grid's rows as
//! text once they scroll off (and the screen, as a temporary tail, when a
//! split enters scroll-back). The markers that anchor a placement in the grid
//! (`anchor`) are zero-width characters the file leaves out, so the file
//! alone can't say where an image was. This keeps that beside it: for each
//! line written to the file that had image cells, where it starts in the
//! file, where each of its grid rows starts in it, and the marked and
//! placeholder cells of each row. The view's rows say which file bytes they
//! show (`ViewLineMapping`), and the bytes say which grid row that was, so a
//! placement is drawn where its rows are in the view, as on the grid.
//!
//! The view lays a line out in rows of the grid's width (`grid_wrap`), so a
//! row of the view is a row of the grid and a cell's column is the same in
//! both.

use super::placeholder::PlaceholderCell;
use std::collections::{BTreeMap, HashMap};

/// Lines with image cells remembered at most; past it the oldest go (the
/// emulator keeps no more placements than this either).
const MAX_LINES: usize = 4096;

/// A placement's marked cell: its column, and which cell of the placement it
/// is (placement, column, row).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MarkedCell {
    pub col: u16,
    pub placement: u32,
    pub dx: u16,
    pub dy: u16,
}

/// What one grid row of a written line holds.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct RowImages {
    pub marked: Vec<MarkedCell>,
    /// The program's placeholder cells, in column order (`row` is unused).
    pub placeholders: Vec<PlaceholderCell>,
}

impl RowImages {
    pub fn is_empty(&self) -> bool {
        self.marked.is_empty() && self.placeholders.is_empty()
    }
}

/// A line written to the backing file that had image cells.
#[derive(Debug, Clone, PartialEq, Eq)]
struct LineImages {
    /// Its length in the file, line ending included.
    len: u64,
    /// Where each grid row it was made of starts, in bytes from the line's
    /// start: the view starts a row there. Rows the file trimmed away (blank
    /// to the end of the line) are left out, as the view has no row for them.
    row_starts: Vec<u32>,
    /// The image cells of the rows that had any, by row.
    rows: Vec<(u16, RowImages)>,
}

/// One grid row of a line about to be written, for [`ScrollbackImages::insert`].
pub(crate) struct WrittenRow {
    /// Where the row starts in the line's text, in bytes.
    pub start: usize,
    pub images: RowImages,
}

/// The lines of a backing file (or of a part of one) that had image cells,
/// by where they start in it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct ScrollbackImages {
    lines: BTreeMap<u64, LineImages>,
}

impl ScrollbackImages {
    /// Remember the line written at byte `at`: its rows, and `text_len`
    /// bytes of text (the line ending follows). Nothing is kept for a line
    /// without image cells.
    pub fn insert(&mut self, at: u64, rows: Vec<WrittenRow>, text_len: usize) {
        if rows.iter().all(|r| r.images.is_empty()) {
            return;
        }
        let mut line = LineImages {
            len: text_len as u64 + 1,
            row_starts: Vec::with_capacity(rows.len()),
            rows: Vec::new(),
        };
        for (i, row) in rows.into_iter().enumerate() {
            if i > 0 && row.start >= text_len {
                break;
            }
            let index = line.row_starts.len() as u16;
            line.row_starts.push(row.start as u32);
            if !row.images.is_empty() {
                line.rows.push((index, row.images));
            }
        }
        if line.rows.is_empty() {
            return;
        }
        self.lines.insert(at, line);
        while self.lines.len() > MAX_LINES {
            self.lines.pop_first();
        }
    }

    /// Keep only the marked cells `keep` accepts, and lines with anything
    /// left.
    pub fn retain(&mut self, keep: impl Fn(&MarkedCell) -> bool) {
        self.lines.retain(|_, line| {
            line.rows.retain_mut(|(_, row)| {
                row.marked.retain(&keep);
                !row.is_empty()
            });
            !line.rows.is_empty()
        });
    }

    /// The image cells of the grid row the view shows from byte `byte`
    /// (where a row of the view starts, or any byte in it).
    pub fn row_at(&self, byte: u64) -> Option<&RowImages> {
        let (&start, line) = self.lines.range(..=byte).next_back()?;
        let offset = byte - start;
        if offset >= line.len {
            return None;
        }
        // The last row starting at or before the byte.
        let index = line
            .row_starts
            .partition_point(|&s| u64::from(s) <= offset)
            .checked_sub(1)?;
        line.rows
            .iter()
            .find(|(i, _)| usize::from(*i) == index)
            .map(|(_, row)| row)
    }
}

/// Where a row of the view comes from: the screen row it is drawn on, and a
/// byte of the backing file it shows.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ViewRow {
    pub screen_row: u16,
    pub byte: u64,
}

/// Each placement's top-left cell and the placeholder cells the view's rows
/// show, as `anchor::scan_screen` finds them on the grid: `lookup` gives a
/// view row's image cells.
pub(crate) fn scan_view<'a>(
    rows: &[ViewRow],
    lookup: impl Fn(u64) -> Option<&'a RowImages>,
) -> (HashMap<u32, (i32, i32)>, Vec<PlaceholderCell>) {
    let mut origins = HashMap::new();
    let mut placeholders = Vec::new();
    for row in rows {
        let Some(images) = lookup(row.byte) else {
            continue;
        };
        let y = i32::from(row.screen_row);
        for cell in &images.marked {
            origins.entry(cell.placement).or_insert((
                i32::from(cell.col) - i32::from(cell.dx),
                y - i32::from(cell.dy),
            ));
        }
        placeholders.extend(images.placeholders.iter().map(|p| PlaceholderCell {
            row: row.screen_row,
            ..*p
        }));
    }
    (origins, placeholders)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn marked(col: u16, placement: u32, dx: u16, dy: u16) -> RowImages {
        RowImages {
            marked: vec![MarkedCell {
                col,
                placement,
                dx,
                dy,
            }],
            placeholders: Vec::new(),
        }
    }

    #[test]
    fn a_byte_finds_the_row_it_is_in() {
        let mut t = ScrollbackImages::default();
        // A line of three rows of 10 bytes, the second with an image cell.
        t.insert(
            100,
            vec![
                WrittenRow {
                    start: 0,
                    images: RowImages::default(),
                },
                WrittenRow {
                    start: 10,
                    images: marked(4, 7, 0, 1),
                },
                WrittenRow {
                    start: 20,
                    images: RowImages::default(),
                },
            ],
            25,
        );
        assert_eq!(t.row_at(99), None);
        assert_eq!(t.row_at(100), None);
        assert_eq!(t.row_at(110), Some(&marked(4, 7, 0, 1)));
        assert_eq!(t.row_at(119), Some(&marked(4, 7, 0, 1)));
        assert_eq!(t.row_at(120), None);
        // The line ending is the line's; past it is not.
        assert_eq!(t.row_at(126), None);
    }

    #[test]
    fn rows_trimmed_from_the_file_are_not_rows_of_the_view() {
        let mut t = ScrollbackImages::default();
        // "ab" and an image's blank cells after it, then a blank row the
        // file trims: the line ending is on the first row.
        t.insert(
            0,
            vec![
                WrittenRow {
                    start: 0,
                    images: marked(2, 1, 0, 0),
                },
                WrittenRow {
                    start: 2,
                    images: marked(0, 1, 0, 1),
                },
            ],
            2,
        );
        assert_eq!(t.row_at(2), Some(&marked(2, 1, 0, 0)));
        // A line with nothing on screen but blank image cells is one row.
        t.insert(
            10,
            vec![WrittenRow {
                start: 0,
                images: marked(0, 2, 0, 0),
            }],
            0,
        );
        assert_eq!(t.row_at(10), Some(&marked(0, 2, 0, 0)));
    }

    #[test]
    fn origins_come_from_the_first_marked_cell_in_view() {
        let mut t = ScrollbackImages::default();
        t.insert(
            0,
            vec![WrittenRow {
                start: 0,
                images: marked(3, 9, 1, 2),
            }],
            0,
        );
        t.insert(
            1,
            vec![WrittenRow {
                start: 0,
                images: marked(2, 9, 0, 3),
            }],
            0,
        );
        let rows = [
            ViewRow {
                screen_row: 5,
                byte: 0,
            },
            ViewRow {
                screen_row: 6,
                byte: 1,
            },
        ];
        let (origins, _) = scan_view(&rows, |b| t.row_at(b));
        assert_eq!(origins.get(&9), Some(&(2, 3)));
    }

    #[test]
    fn retain_drops_lines_left_with_nothing() {
        let mut t = ScrollbackImages::default();
        t.insert(
            0,
            vec![WrittenRow {
                start: 0,
                images: marked(0, 1, 0, 0),
            }],
            0,
        );
        t.retain(|c| c.placement != 1);
        assert_eq!(t, ScrollbackImages::default());
    }
}
