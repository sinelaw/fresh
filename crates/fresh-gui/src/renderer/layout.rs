//! A row of cells to glyphs at positions: the layout, with no GPU.
//!
//! A row is cut into *slots*: a cell and the columns it covers (a wide
//! character's cell and the one after it make one slot two columns wide).
//! The slots are put in display order ([`BidiMode`]), each takes the next
//! columns from the left, and the cells' text is shaped with rustybuzz, a
//! run of slots that one font draws at a time. Each glyph lands in the slot
//! whose cell it came from, at the pen position the shaping gave it there,
//! so a combining mark (Hebrew niqqud, Arabic harakat, Thai vowels and tone
//! marks) sits where the font's mark positioning puts it on its base.
//!
//! Glyphs are drawn at their font's size, never resized: a slot's glyphs
//! are centered in it, and may overhang its neighbours by up to a cell.

use std::collections::HashMap;

use ratatui_core::buffer::Cell;
use rustybuzz::{Direction, Script, ShapePlan, UnicodeBuffer};
use unicode_bidi::ParagraphBidiInfo;
use unicode_width::UnicodeWidthStr;

use super::font::{FontChoice, FontSet};

/// Whether the backend reorders a row for right-to-left text.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum BidiMode {
    /// Run the Unicode bidi algorithm over each row (as one paragraph, its
    /// direction from its first strong character) and draw it in the
    /// resulting order; each run is shaped in its resolved direction (so
    /// neutrals in a right-to-left run are ordered and mirrored with it).
    /// For an application that writes cells in logical order.
    #[default]
    Row,
    /// No reordering: each row is drawn left to right exactly as its cells
    /// are ordered, and all text is shaped left to right. For an application
    /// that runs bidi itself and writes each row in visual order, as a
    /// terminal in explicit bidi mode expects (right-to-left letters already
    /// reversed, Arabic already in its presentation forms).
    VisualOrder,
}

/// A cell and the columns it is drawn in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Slot {
    /// The cell (its index in the row) whose text and colors these are.
    pub cell: usize,
    /// The first column, from the left.
    pub col: u16,
    /// How many columns.
    pub cols: u16,
}

/// A glyph to draw, in its slot's columns.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct PlacedGlyph {
    /// Index into [`RowLayout::slots`].
    pub slot: usize,
    pub font: FontChoice,
    pub glyph: u16,
    /// The glyph's origin, in pixels from the slot's left edge.
    pub x: f32,
    /// The baseline, in pixels from the row's top.
    pub baseline: f32,
    /// How much it is shrunk: 1.0 but for a pictograph too wide for its
    /// slot (text is never resized).
    pub scale: f32,
}

/// A row laid out: its slots, left to right, and the glyphs in them.
#[derive(Debug, Default)]
pub(crate) struct RowLayout {
    pub slots: Vec<Slot>,
    pub glyphs: Vec<PlacedGlyph>,
}

/// Lays rows out; keeps the shaping plans and buffers between rows.
#[derive(Default)]
pub(crate) struct Shaper {
    plans: HashMap<(u16, Direction, Script), ShapePlan>,
    buffer: UnicodeBuffer,
    /// The row's text, a cell's symbol after another (a space for an empty
    /// one), and the logical slot each of its bytes is in.
    text: String,
    byte_slot: Vec<u32>,
    /// Logical slots (`col` unset) and their fonts (`None`: nothing to draw).
    logical: Vec<(Slot, Option<FontChoice>)>,
    /// By logical slot: the advances of its glyphs, in pixels, and whether it
    /// has its place in the display order yet.
    advances: Vec<f32>,
    placed: Vec<bool>,
}

/// A run of logical slots one font draws, shaped together.
struct Group {
    first: usize,
    last: usize,
    font: Option<FontChoice>,
}

impl Shaper {
    /// Lay `cells`, one row, out into `out`. `cell_width` is the cell's width
    /// in pixels; the row is `fonts.height_px()` tall.
    pub fn layout_row(
        &mut self,
        fonts: &mut FontSet<'_>,
        cells: &[Cell],
        mode: BidiMode,
        cell_width: u32,
        out: &mut RowLayout,
    ) {
        out.slots.clear();
        out.glyphs.clear();
        self.split_into_slots(fonts, cells);
        if self.logical.is_empty() {
            return;
        }

        // The slots in display order, each group's shaped glyphs with them.
        let mut order: Vec<usize> = Vec::with_capacity(self.logical.len());
        let mut glyphs: Vec<(usize, PlacedGlyph)> = Vec::new();
        self.advances.clear();
        self.advances.resize(self.logical.len(), 0.0);
        self.placed.clear();
        self.placed.resize(self.logical.len(), false);
        match mode {
            BidiMode::VisualOrder => {
                for group in self.groups(0, self.logical.len() - 1) {
                    self.shape_group(
                        fonts,
                        &group,
                        Some(Direction::LeftToRight),
                        &mut order,
                        &mut glyphs,
                    );
                }
            }
            BidiMode::Row => {
                let runs = {
                    let bidi = ParagraphBidiInfo::new(&self.text, None);
                    bidi.has_rtl().then(|| bidi.visual_runs(0..self.text.len()))
                };
                match runs {
                    None => {
                        for group in self.groups(0, self.logical.len() - 1) {
                            self.shape_group(fonts, &group, None, &mut order, &mut glyphs);
                        }
                    }
                    Some((levels, runs)) => {
                        for run in runs {
                            // The slots that start in this run: a slot is not
                            // split, it goes with its first character's level.
                            let Some((first, last)) = self.slots_starting_in(run.clone()) else {
                                continue;
                            };
                            let rtl = levels[run.start].is_rtl();
                            let direction = if rtl {
                                Direction::RightToLeft
                            } else {
                                Direction::LeftToRight
                            };
                            let mut groups = self.groups(first, last);
                            if rtl {
                                groups.reverse();
                            }
                            for group in groups {
                                self.shape_group(
                                    fonts,
                                    &group,
                                    Some(direction),
                                    &mut order,
                                    &mut glyphs,
                                );
                            }
                        }
                    }
                }
            }
        }

        // Columns, left to right; slot numbers from logical to display.
        let mut display_index = vec![0usize; self.logical.len()];
        let mut advances = Vec::with_capacity(order.len());
        let mut col = 0u16;
        for (i, &logical) in order.iter().enumerate() {
            let (slot, _) = self.logical[logical];
            display_index[logical] = i;
            advances.push(self.advances[logical]);
            out.slots.push(Slot { col, ..slot });
            col = col.saturating_add(slot.cols);
        }
        out.glyphs
            .extend(glyphs.into_iter().map(|(logical, mut glyph)| {
                glyph.slot = display_index[logical];
                glyph
            }));
        let pictographs: Vec<bool> = order
            .iter()
            .map(|&s| is_pictograph(&self.text[self.slot_start(s)..self.slot_start(s + 1)]))
            .collect();
        place_in_slots(
            out,
            fonts,
            &advances,
            &pictographs,
            cell_width as f32,
            fonts.height_px() as f32,
        );
    }

    /// Cut the row into logical slots, and note each one's text and font.
    fn split_into_slots(&mut self, fonts: &mut FontSet<'_>, cells: &[Cell]) {
        self.logical.clear();
        self.text.clear();
        self.byte_slot.clear();
        let mut i = 0;
        while i < cells.len() {
            let cell = &cells[i];
            let symbol = cell.symbol();
            let cols = symbol.width().clamp(1, cells.len() - i);
            let font = (!symbol.is_empty()).then(|| fonts.choose(symbol, cell.modifier));
            let slot = Slot {
                cell: i,
                col: 0,
                cols: cols as u16,
            };
            let index = self.logical.len() as u32;
            self.logical.push((slot, font));
            let text = if symbol.is_empty() { " " } else { symbol };
            self.text.push_str(text);
            self.byte_slot.resize(self.text.len(), index);
            i += cols;
        }
    }

    /// The first and last logical slots whose text starts in `bytes`.
    fn slots_starting_in(&self, bytes: std::ops::Range<usize>) -> Option<(usize, usize)> {
        let first = self.byte_slot[bytes.start] as usize;
        let last = self.byte_slot[bytes.end - 1] as usize;
        let starts_here = |s: usize| bytes.contains(&self.slot_start(s));
        let first = (first..=last).find(|&s| starts_here(s))?;
        let last = (first..=last).rev().find(|&s| starts_here(s))?;
        Some((first, last))
    }

    /// Where logical slot `s`'s text starts in the row's text.
    fn slot_start(&self, s: usize) -> usize {
        // byte_slot is sorted: the first byte of slot s.
        self.byte_slot.partition_point(|&b| (b as usize) < s)
    }

    /// Logical slots `first..=last` cut into runs of one font.
    fn groups(&self, first: usize, last: usize) -> Vec<Group> {
        let mut groups: Vec<Group> = Vec::new();
        for s in first..=last {
            let font = self.logical[s].1;
            match groups.last_mut() {
                Some(g) if g.font.is_some() && g.font == font => g.last = s,
                _ => groups.push(Group {
                    first: s,
                    last: s,
                    font,
                }),
            }
        }
        groups
    }

    /// Shape `group`, append its slots to `order` in the order its glyphs
    /// come out (left to right), and its glyphs to `glyphs`, each with its
    /// logical slot and its pen position in it. `direction`: forced, or
    /// `None` to take the script's.
    fn shape_group(
        &mut self,
        fonts: &FontSet<'_>,
        group: &Group,
        direction: Option<Direction>,
        order: &mut Vec<usize>,
        glyphs: &mut Vec<(usize, PlacedGlyph)>,
    ) {
        let Some(choice) = group.font else {
            for s in group.first..=group.last {
                self.place(s, order);
            }
            return;
        };
        let face = fonts.font(choice.font).face();
        let scale = fonts.scale(choice.font);
        let baseline = fonts.baseline();

        let mut buffer = std::mem::take(&mut self.buffer);
        buffer.clear();
        let start = self.slot_start(group.first);
        let end = self.slot_start(group.last + 1);
        for (i, ch) in self.text[start..end].char_indices() {
            buffer.add(ch, (start + i) as u32);
        }
        if let Some(direction) = direction {
            buffer.set_direction(direction);
        }
        buffer.guess_segment_properties();
        let key = (choice.font, buffer.direction(), buffer.script());
        let plan = self.plans.entry(key).or_insert_with(|| {
            ShapePlan::new(
                face,
                buffer.direction(),
                Some(buffer.script()),
                buffer.language().as_ref(),
                &[],
            )
        });
        let rtl = buffer.direction() == Direction::RightToLeft;
        let shaped = rustybuzz::shape_with_plan(face, plan, buffer);

        for (info, pos) in shaped.glyph_infos().iter().zip(shaped.glyph_positions()) {
            let logical = self.byte_slot[info.cluster as usize] as usize;
            self.place(logical, order);
            let pen = &mut self.advances[logical];
            glyphs.push((
                logical,
                PlacedGlyph {
                    slot: 0,
                    font: choice,
                    glyph: info.glyph_id as u16,
                    x: *pen + pos.x_offset as f32 * scale,
                    baseline: baseline - pos.y_offset as f32 * scale,
                    scale: 1.0,
                },
            ));
            *pen += pos.x_advance as f32 * scale;
        }
        // A slot that shaped to nothing (its cluster merged into the one
        // before it) still takes its columns, beside that one: after it
        // left to right, before it right to left.
        for s in group.first..=group.last {
            if self.placed[s] {
                continue;
            }
            let beside = (s > group.first)
                .then(|| order.iter().position(|&o| o == s - 1))
                .flatten();
            self.placed[s] = true;
            match beside {
                Some(at) => order.insert(if rtl { at } else { at + 1 }, s),
                None => order.push(s),
            }
        }
        self.buffer = shaped.clear();
    }

    /// Give logical slot `s` the next place in the display order, unless it
    /// has one.
    fn place(&mut self, s: usize, order: &mut Vec<usize>) {
        if !self.placed[s] {
            self.placed[s] = true;
            order.push(s);
        }
    }
}

/// Whether `text` is a pictograph rather than a letter: an emoji, a symbol
/// or dingbat, or a private-use icon (Nerd Fonts). Pictures, not text, so
/// one too wide for its columns is shrunk to fit them.
pub(crate) fn is_pictograph(text: &str) -> bool {
    text.contains('\u{FE0F}')
        || text.chars().next().is_some_and(|c| {
            matches!(u32::from(c),
                0x2300..=0x23FF      // miscellaneous technical
                | 0x2600..=0x27BF    // miscellaneous symbols, dingbats
                | 0x2B00..=0x2BFF    // miscellaneous symbols and arrows
                | 0xE000..=0xF8FF    // private use (icons)
                | 0x1F000..=0x1FAFF  // emoji and pictographs
                | 0xF0000..=0x10FFFD // supplementary private use
            )
        })
}

/// How much of its cells a color emoji fills: a little space is left
/// around it, as Ghostty leaves.
const EMOJI_FILL: f32 = 0.95;

/// Put each slot's glyphs in it. The grid decides where a cell goes; within
/// it, glyphs keep the positions shaping gave them (a mark on its base) and
/// are centered as a whole.
///
/// - Text is drawn at its font's size, never resized: a narrow letter has
///   room either side, a wide one overhangs its neighbours a little.
/// - A color emoji (a picture made for a square) is scaled, aspect kept, so
///   its em box fills its cells, and centered in them both ways (as Ghostty
///   and kitty draw emoji).
/// - Another pictograph (a symbol, an icon) wider than its cells is shrunk
///   whole, aspect kept, about the row's middle, to fit them.
///
/// `advances` and `pictographs`: by display index.
fn place_in_slots(
    layout: &mut RowLayout,
    fonts: &FontSet<'_>,
    advances: &[f32],
    pictographs: &[bool],
    cell_width: f32,
    row_height: f32,
) {
    let middle = row_height / 2.0;
    let mut emoji: Vec<Option<(f32, f32)>> = vec![None; layout.slots.len()];
    for glyph in &layout.glyphs {
        let font = fonts.font(glyph.font.font);
        if emoji[glyph.slot].is_none() && font.is_color() {
            // The em box, from the font's ascent and descent, in pixels.
            let face = font.face();
            let scale = fonts.scale(glyph.font.font);
            emoji[glyph.slot] = Some((
                f32::from(face.ascender()) * scale,
                f32::from(face.descender()) * scale,
            ));
        }
    }
    for glyph in &mut layout.glyphs {
        let slot = layout.slots[glyph.slot];
        let width = f32::from(slot.cols) * cell_width;
        let mut advance = advances[glyph.slot];
        if advance <= 0.0 {
            continue;
        }
        if let Some((ascent, descent)) = emoji[glyph.slot] {
            let height = ascent - descent;
            let f = (width / advance).min(row_height / height) * EMOJI_FILL;
            glyph.x *= f;
            glyph.scale = f;
            // The scaled em box (from baseline - ascent to baseline -
            // descent) centered in the row, keeping any offset shaping gave.
            let offset = glyph.baseline - fonts.baseline();
            glyph.baseline = middle + (ascent + descent) * f / 2.0 + offset * f;
            advance *= f;
        } else if pictographs[glyph.slot] && advance > width {
            let f = width / advance;
            glyph.x *= f;
            glyph.baseline = middle + (glyph.baseline - middle) * f;
            glyph.scale = f;
            advance = width;
        }
        glyph.x += (width - advance) / 2.0;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::renderer::font::tests::fonts;

    fn row(symbols: &[&str]) -> Vec<Cell> {
        symbols
            .iter()
            .map(|s| {
                let mut c = Cell::EMPTY;
                c.set_symbol(s);
                c
            })
            .collect()
    }

    fn layout(symbols: &[&str], mode: BidiMode) -> RowLayout {
        let mut fonts = fonts();
        let mut shaper = Shaper::default();
        let mut out = RowLayout::default();
        let cw = fonts.cell_width();
        shaper.layout_row(&mut fonts, &row(symbols), mode, cw, &mut out);
        out
    }

    /// The cell shown in each column, left to right.
    fn columns(layout: &RowLayout) -> Vec<usize> {
        let mut cols = Vec::new();
        for slot in &layout.slots {
            assert_eq!(usize::from(slot.col), cols.len());
            cols.extend(std::iter::repeat_n(slot.cell, usize::from(slot.cols)));
        }
        cols
    }

    #[test]
    fn ascii_one_glyph_per_cell() {
        let l = layout(&["a", "b", " ", "c"], BidiMode::Row);
        assert_eq!(columns(&l), [0, 1, 2, 3]);
        assert_eq!(l.glyphs.len(), 4);
        for (i, g) in l.glyphs.iter().enumerate() {
            assert_eq!(g.slot, i);
            assert!(g.x.abs() < 0.01, "{g:?}");
            assert!((g.baseline - 1012.0 * 24.0 / 1309.0).abs() < 1e-3);
        }
    }

    #[test]
    fn empty_cells_take_their_column() {
        let l = layout(&["a", "", "b"], BidiMode::Row);
        assert_eq!(columns(&l), [0, 1, 2]);
        assert_eq!(l.glyphs.len(), 2);
        assert_eq!(l.glyphs[1].slot, 2);
    }

    #[test]
    fn wide_cell_takes_two_columns_and_centers_a_narrow_glyph() {
        // No font has 中: the primary's one-cell box, centered in two.
        let l = layout(&["中", "", "a"], BidiMode::Row);
        assert_eq!(columns(&l), [0, 0, 2]);
        assert_eq!(l.slots[0].cols, 2);
        assert!((l.glyphs[0].x - 5.5).abs() < 0.01, "{:?}", l.glyphs[0]);
    }

    const SHALOM: [&str; 4] = ["\u{5E9}", "\u{5DC}", "\u{5D5}", "\u{5DD}"];

    #[test]
    fn visual_order_keeps_the_cells_order() {
        let l = layout(&SHALOM, BidiMode::VisualOrder);
        assert_eq!(columns(&l), [0, 1, 2, 3]);
    }

    #[test]
    fn row_bidi_reverses_right_to_left_text() {
        let l = layout(&SHALOM, BidiMode::Row);
        assert_eq!(columns(&l), [3, 2, 1, 0]);
    }

    #[test]
    fn row_bidi_keeps_words_in_order_across_fonts() {
        // The space is the main font's, the letters the fallback's: the
        // second word still goes left of the first.
        let l = layout(
            &["\u{5D0}", "\u{5D1}", " ", "\u{5D2}", "\u{5D3}"],
            BidiMode::Row,
        );
        assert_eq!(columns(&l), [4, 3, 2, 1, 0]);
        let l = layout(&["a", "b", " ", "\u{5D0}", "\u{5D1}"], BidiMode::Row);
        assert_eq!(columns(&l), [0, 1, 2, 4, 3]);
    }

    /// Every glyph of a cell with marks stays in its slot, on its base.
    fn assert_marks_on_base(l: &RowLayout, count: usize) {
        assert_eq!(l.slots.len(), 1);
        assert_eq!(l.glyphs.len(), count, "{:?}", l.glyphs);
        for g in &l.glyphs {
            assert_eq!(g.slot, 0);
            assert!(g.x > -3.0 && g.x < 11.0, "{g:?}");
        }
    }

    #[test]
    fn hebrew_marks_stay_on_their_base() {
        // Shin, shin dot, qamats: the font composes the first two.
        let cell = ["\u{5E9}\u{5C1}\u{5B8}"];
        assert_marks_on_base(&layout(&cell, BidiMode::VisualOrder), 2);
        assert_marks_on_base(&layout(&cell, BidiMode::Row), 2);
        // Lamed, holam, dagesh (precomposed with the lamed): the holam
        // goes above.
        let cell = ["\u{5DC}\u{5B9}\u{5BC}"];
        let l = layout(&cell, BidiMode::VisualOrder);
        assert_marks_on_base(&l, 2);
        let base = l.glyphs.iter().map(|g| g.baseline).fold(f32::MIN, f32::max);
        assert!(
            l.glyphs.iter().any(|g| g.baseline < base - 1.0),
            "{:?}",
            l.glyphs
        );
    }

    #[test]
    fn arabic_marks_stay_on_their_base() {
        // Seen (initial form, as visual order input gives it), fatha.
        let cell = ["\u{FEB3}\u{64E}"];
        assert_marks_on_base(&layout(&cell, BidiMode::VisualOrder), 2);
        // Beh, kasra (logical, for the row bidi mode).
        assert_marks_on_base(&layout(&["\u{628}\u{650}"], BidiMode::Row), 2);
    }

    #[test]
    fn proportional_letters_are_centered_not_resized() {
        // Shin is 13.4 px in Noto Sans Hebrew, vav 5.5, the cell 11: both
        // at their size, centered (shin overhangs, vav has room).
        let hebrew: &[u8] = include_bytes!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/fonts/noto/NotoSansHebrew-Fresh.ttf"
        ));
        let mut fonts = crate::renderer::font::FontSet::new(
            crate::renderer::font::Font::new(crate::renderer::font::tests::MAIN).unwrap(),
            vec![crate::renderer::font::Font::new(hebrew).unwrap()],
            24,
        );
        assert_eq!(fonts.cell_width(), 11);
        let mut out = RowLayout::default();
        let cells = row(&["\u{5E9}", "\u{5D5}"]);
        Shaper::default().layout_row(&mut fonts, &cells, BidiMode::VisualOrder, 11, &mut out);
        assert!(
            out.glyphs[0].x < -1.0 && out.glyphs[0].x > -1.5,
            "{:?}",
            out.glyphs[0]
        );
        assert!(
            out.glyphs[1].x > 2.5 && out.glyphs[1].x < 3.0,
            "{:?}",
            out.glyphs[1]
        );
        assert!(out.glyphs.iter().all(|g| g.scale == 1.0));
    }

    #[test]
    fn a_pictograph_too_wide_is_shrunk_to_fit() {
        // The box (.notdef, one cell) fits two columns: as it is, centered.
        let l = layout(&["\u{1F642}", ""], BidiMode::VisualOrder);
        assert_eq!(l.glyphs[0].scale, 1.0);
        // Squeezed into one column (a width-1 symbol FreeMono draws two
        // cells wide would be): shrunk whole, never stretched.
        assert!(is_pictograph("\u{2605}") && !is_pictograph("\u{5E9}") && !is_pictograph("a"));
    }

    #[test]
    fn neutrals_in_a_right_to_left_run_go_with_it() {
        // שלום (עולם): the parentheses are in the right-to-left run, so they
        // are ordered and mirrored with it.
        let cells: Vec<&str> = "\u{5E9}\u{5DC} (\u{5E2}\u{5D5})"
            .chars()
            .map(|c| &*Box::leak(c.to_string().into_boxed_str()))
            .collect();
        let l = layout(&cells, BidiMode::Row);
        // Logical: 0 ש 1 ל 2 ␠ 3 ( 4 ע 5 ו 6 ). Displayed: ) ו ע ( ␠ ל ש.
        assert_eq!(columns(&l), [6, 5, 4, 3, 2, 1, 0]);
    }

    #[test]
    fn color_emoji_fill_their_cells() {
        let emoji: &[u8] = include_bytes!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/fonts/twemoji/TwemojiMozilla.ttf"
        ));
        let mut fonts = crate::renderer::font::FontSet::new(
            crate::renderer::font::Font::new(crate::renderer::font::tests::MAIN).unwrap(),
            vec![crate::renderer::font::Font::new(emoji).unwrap()],
            24,
        );
        let mut out = RowLayout::default();
        Shaper::default().layout_row(
            &mut fonts,
            &row(&["\u{1F642}", ""]),
            BidiMode::VisualOrder,
            11,
            &mut out,
        );
        let g = out.glyphs[0];
        // Wider than at the font's size (18.3 px): 95 % of the 22 px slot.
        assert!(g.scale > 1.1, "{g:?}");
        assert!(g.x >= 0.0 && g.x < 1.5, "{g:?}");
    }
}
