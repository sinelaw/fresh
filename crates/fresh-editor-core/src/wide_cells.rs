//! The last pass over a frame: a wide glyph's continuation cells are its own.
//!
//! A grapheme cluster two cells wide is painted into the first of them, and
//! the cells after it are *continuation* cells — nothing of their own shows
//! there, because the terminal drew the glyph over them when it advanced two
//! columns. The byte stream a backend sends must therefore say nothing about
//! them at all: a write aimed at a continuation cell arrives where the
//! terminal's cursor actually is, which is past the glyph, so it lands on the
//! cell *after* the cluster and pushes the rest of the row one column right.
//!
//! ratatui's own diff normally skips them for that reason, but it makes an
//! exception for a cluster containing `U+FE0F`: terminals disagree about
//! whether an emoji-presentation sequence is one cell or two, and the ones
//! that draw it in one leave stale content in the cell after it, so the diff
//! clears that cell explicitly. On a terminal that *does* give the sequence
//! two columns — which is what this editor measures it at everywhere else —
//! that clear is the write described above: `⚠️` came out as the glyph plus a
//! blank, and every cell after it on the row was one column right of where
//! the cursor, the column rulers and the next partial repaint expected it
//! (issue #3956).
//!
//! [`reserve_wide_glyph_cells`] states the rule once, for every wide cluster
//! rather than only that one case, by marking those cells
//! [`skip`](ratatui::buffer::Cell::set_skip): the diff leaves them out and
//! repositions the cursor for the next cell that is really there.
//!
//! # What this costs
//!
//! The clear is gone for every terminal, not only the ones that advance two
//! columns. On a terminal that draws an emoji-presentation sequence in *one*
//! column, whatever stood in the cell after it stays on screen until
//! something else dirties that cell. That is the better half of the trade:
//! this editor measures the sequence at two columns everywhere — layout, the
//! column model, wrapping — so on a one-column terminal the row is already a
//! cell out, and the clear cannot put it right; it only exchanges a stale
//! cell for a shifted row. There is no capability this could branch on.
//!
//! Two consequences worth knowing: the frame after a wide glyph goes away
//! sends one redundant blank per continuation cell, because `skip` is part of
//! a cell's identity; and a test backend, which models a terminal that does
//! not know a glyph covers two cells, keeps whatever those cells held before
//! — so a test reading one of them reads the stale character rather than a
//! blank.

use ratatui::buffer::Buffer;

/// Mark the continuation cells of every wide glyph in `buf` as skipped, so no
/// backend writes them.
///
/// Call this once per frame, after everything has been painted: a cell that is
/// a continuation can only be known from the cluster beside it, and a later
/// pass may have replaced either.
pub fn reserve_wide_glyph_cells(buf: &mut Buffer) {
    use crate::primitives::display_width::str_width;

    let area = *buf.area();
    for y in area.top()..area.bottom() {
        let mut x = area.left();
        while x < area.right() {
            // A single-byte symbol is ASCII and never wide; checking the
            // length first keeps the whole-frame walk off the width tables
            // for the cells that are almost all of them.
            //
            // A symbol holding a control character is measured as one cell
            // whatever `unicode-width` makes of it, as `shell::fold`'s painter
            // also insists. A cell can be given a whole escape sequence as its
            // symbol — that is how the OSC 8 hyperlink pass writes a link —
            // and `unicode-width` counts the sequence's visible bytes, so such
            // a cell would otherwise measure tens of columns and this walk
            // would strike out the rest of the row.
            let symbol = buf[(x, y)].symbol();
            // At least one: a symbol can measure zero columns — a lone
            // combining mark is two bytes and no cell — and the walk has to
            // leave the cell it is standing on.
            let width = match symbol.len() > 1 && !symbol.chars().any(char::is_control) {
                true => (str_width(symbol) as u16).max(1),
                false => 1,
            };
            for cx in (x + 1)..(x + width).min(area.right()) {
                buf[(cx, y)].set_skip(true);
            }
            x += width;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ratatui::layout::Rect;
    use ratatui::style::Style;

    fn row(cells: &str) -> Buffer {
        let mut buf = Buffer::empty(Rect::new(0, 0, 12, 1));
        buf.set_string(0, 0, cells, Style::default());
        buf
    }

    /// The bytes a backend is handed must jump from a wide glyph to the next
    /// cell that is really there. An emoji-presentation sequence used to be
    /// the exception: its continuation cell was sent, and because a backend
    /// writes a cell adjacent to the last one without repositioning, that
    /// blank landed past the glyph and shifted the rest of the row (#3956).
    ///
    /// The assertions on the unpatched buffer below pin ratatui 0.30's own
    /// behaviour, so a change to it fails here instead of quietly bringing
    /// the bug back.
    #[test]
    fn a_wide_glyphs_continuation_cell_is_not_sent() {
        // The row the glyph is painted over: a repaint, which is when the
        // continuation cell differs from what the terminal already shows and
        // so becomes a candidate for being sent at all.
        let previous = row("abXYZW");
        let sent =
            |b: &Buffer| -> Vec<u16> { previous.diff(b).iter().map(|&(x, _, _)| x).collect() };

        // The behaviour being compensated for, stated so that a change in it
        // is a failure here rather than a silent return of the bug: without
        // the pass, the emoji-presentation sequence's continuation cell is
        // sent, and the natively-wide glyphs' are not.
        assert!(sent(&row("ab\u{26A0}\u{FE0F}cd")).contains(&3));
        assert!(!sent(&row("ab\u{1F600}cd")).contains(&3));
        assert!(!sent(&row("ab\u{4E2D}cd")).contains(&3));

        for text in ["ab\u{26A0}\u{FE0F}cd", "ab\u{1F600}cd", "ab\u{4E2D}cd"] {
            let mut next = row(text);
            reserve_wide_glyph_cells(&mut next);
            let sent = sent(&next);
            assert!(
                !sent.contains(&3),
                "{text:?}: column 3 is the glyph's second cell and must not be sent, got {sent:?}"
            );
            // The glyph itself and the text after it still are.
            assert!(sent.contains(&2), "{text:?}: the glyph, got {sent:?}");
            assert!(sent.contains(&4), "{text:?}: the `c`, got {sent:?}");
        }
    }

    /// A cell whose symbol is a whole escape sequence is one cell, not as
    /// many as its visible bytes — otherwise this walk would strike out the
    /// rest of the row and skip any wide glyph left on it.
    #[test]
    fn an_escape_sequence_symbol_claims_one_cell() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 12, 1));
        buf.set_string(0, 0, "ab\u{26A0}\u{FE0F}cd", Style::default());
        // What `apply_osc8_to_cells` writes: a link wrapped around one cell.
        buf[(0, 0)].set_symbol("\x1b]8;;https://example.com\x07a\x1b]8;;\x07");
        reserve_wide_glyph_cells(&mut buf);

        // Only the glyph's own continuation cell is struck out.
        let skipped: Vec<u16> = (0..12).filter(|&x| buf[(x, 0)].skip).collect();
        assert_eq!(skipped, vec![3]);
    }

    /// Narrow text is untouched — every cell of it is still sent.
    #[test]
    fn narrow_cells_are_all_still_sent() {
        let previous = row("ABCDEF");
        let mut next = row("abcdef");
        reserve_wide_glyph_cells(&mut next);
        let sent: Vec<u16> = previous.diff(&next).iter().map(|&(x, _, _)| x).collect();
        assert_eq!(sent, vec![0, 1, 2, 3, 4, 5]);
    }
}
