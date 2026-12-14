//! Rows of cells to what the GPU draws, with no GPU: backgrounds, glyph
//! tiles (rasterized into the atlas the first time) and lines.

use std::collections::HashSet;

use ratatui_core::buffer::Cell;
use ratatui_core::style::Modifier;

use super::atlas::{Atlas, AtlasRect, Lookup};
use super::color::{pack, CellColors, ColorTable, Rgb};
use super::color_glyph::{is_color, rasterize_color};
use super::font::{Decorations, FontChoice, FontSet};
use super::gpu::Instances;
use super::layout::{BidiMode, PlacedGlyph, RowLayout, Shaper};
use super::raster::{rasterize, RasterParams};

/// A glyph as rasterized: which, and where in its tile (positions in eighths
/// of a pixel).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct GlyphKey {
    font: FontChoice,
    glyph: u16,
    cols: u16,
    x: i32,
    baseline: i32,
    /// The glyph's scale (1.0 but for pictographs and emoji), in 1/1024ths.
    scale: u16,
    /// Drawn in its own colors (COLR, or a color bitmap).
    color: bool,
}

impl GlyphKey {
    fn new(fonts: &FontSet<'_>, glyph: &PlacedGlyph, cols: u16) -> Self {
        let color = is_color(fonts.font(glyph.font.font).face(), glyph.glyph);
        let mut font = glyph.font;
        if color {
            font.fake_bold = false;
            font.fake_italic = false;
        }
        Self {
            font,
            color,
            glyph: glyph.glyph,
            cols,
            x: (glyph.x * 8.0).round() as i32,
            baseline: (glyph.baseline * 8.0).round() as i32,
            scale: (glyph.scale * 1024.0)
                .round()
                .clamp(1.0, f32::from(u16::MAX)) as u16,
        }
    }

    /// How to rasterize it, in a `cell_width` × `cell_height` cell: into a
    /// tile its slot's width plus [`OVERHANG`] cells either side.
    fn params(&self, fonts: &FontSet<'_>, cell_width: u32, cell_height: u32) -> RasterParams {
        RasterParams {
            width: tile_cols(self.cols) * cell_width,
            height: cell_height,
            x: self.x as f32 / 8.0 + (OVERHANG * cell_width) as f32,
            baseline: self.baseline as f32 / 8.0,
            scale: fonts.scale(self.font.font) * f32::from(self.scale) / 1024.0,
            fake_bold: self.font.fake_bold,
            fake_italic: self.font.fake_italic,
        }
    }
}

/// How many cells a glyph may reach past its slot on either side (drawn at
/// its font's size, a proportional font's wide letter overhangs a little).
const OVERHANG: u32 = 1;

/// A tile's width in cells, for a slot `cols` wide.
fn tile_cols(cols: u16) -> u32 {
    u32::from(cols) + 2 * OVERHANG
}

/// The colors cells are drawn with.
pub(crate) struct Palette {
    pub table: ColorTable,
    pub reset_fg: Rgb,
    pub reset_bg: Rgb,
}

/// Paints rows: lays them out, finds or rasterizes their glyphs, and adds
/// what to draw to [`Painter::instances`] and new glyphs to
/// [`Painter::uploads`].
pub(crate) struct Painter<'f> {
    pub fonts: FontSet<'f>,
    pub cell: (u32, u32),
    pub decorations: Decorations,
    pub bidi: BidiMode,
    shaper: Shaper,
    layout: RowLayout,
    atlas: Atlas<GlyphKey>,
    /// Glyphs that draw nothing (spaces): no tile.
    blank: HashSet<GlyphKey>,
    colors: Vec<CellColors>,
    owner: Vec<usize>,
    pub instances: Instances,
    /// New tiles, to copy into the atlas texture before drawing.
    pub uploads: Vec<(AtlasRect, Vec<u8>)>,
    /// Glyphs left out for want of room in the atlas this frame.
    pub dropped: usize,
}

impl<'f> Painter<'f> {
    pub fn new(fonts: FontSet<'f>, bidi: BidiMode, atlas_size: u32) -> Self {
        let cell = (fonts.cell_width(), fonts.height_px());
        let decorations = fonts.primary().decorations(cell.1);
        Self {
            fonts,
            cell,
            decorations,
            bidi,
            shaper: Shaper::default(),
            layout: RowLayout::default(),
            atlas: Atlas::new(atlas_size, atlas_size, cell.0, cell.1),
            blank: HashSet::new(),
            colors: Vec::new(),
            owner: Vec::new(),
            instances: Instances::default(),
            uploads: Vec::new(),
            dropped: 0,
        }
    }

    /// Start a frame: nothing to draw yet. The `frame` passed to
    /// [`paint_row`](Self::paint_row) must grow from one frame to the next
    /// (the atlas never lets go of what the current frame draws).
    pub fn begin(&mut self) {
        self.instances.clear();
        self.uploads.clear();
        self.dropped = 0;
    }

    /// Paint `row`, the cells of grid row `y`, over what was there, as frame
    /// `frame`.
    pub fn paint_row(&mut self, row: &[Cell], y: u32, palette: &Palette, frame: u64) {
        let (cw, ch) = self.cell;
        let top = (y * ch) as f32;
        self.colors.clear();
        self.colors.extend(
            row.iter()
                .map(|c| CellColors::of(c, &palette.table, palette.reset_fg, palette.reset_bg)),
        );
        self.shaper
            .layout_row(&mut self.fonts, row, self.bidi, cw, &mut self.layout);

        // Which cell each column belongs to: a wide character's cell owns
        // the column after it too (whose own cell is an empty one).
        self.owner.clear();
        self.owner.extend(0..row.len());
        for slot in &self.layout.slots {
            for col in slot.cell..(slot.cell + usize::from(slot.cols)).min(row.len()) {
                self.owner[col] = slot.cell;
            }
        }
        for slot in &self.layout.slots {
            let rect = [
                f32::from(slot.col) * cw as f32,
                top,
                f32::from(slot.cols) * cw as f32,
                ch as f32,
            ];
            // The background stays with the column, the text moves with its
            // cell (they differ only where bidi reorders).
            let bg = self.colors[self.owner[usize::from(slot.col)]].bg;
            self.instances.background(rect, pack(bg, 255));
            let colors = self.colors[slot.cell];
            if colors.alpha == 0 {
                continue;
            }
            let modifier = row[slot.cell].modifier;
            for (wanted, (from, to)) in [
                (Modifier::UNDERLINED, self.decorations.underline),
                (Modifier::CROSSED_OUT, self.decorations.strike),
            ] {
                if modifier.contains(wanted) && to > from {
                    let color = if wanted == Modifier::UNDERLINED {
                        colors.underline
                    } else {
                        colors.fg
                    };
                    self.instances.line(
                        [rect[0], top + from as f32, rect[2], (to - from) as f32],
                        pack(color, colors.alpha),
                    );
                }
            }
        }

        for glyph in &self.layout.glyphs {
            let slot = self.layout.slots[glyph.slot];
            let colors = self.colors[slot.cell];
            if colors.alpha == 0 {
                continue;
            }
            let key = GlyphKey::new(&self.fonts, glyph, slot.cols);
            if self.blank.contains(&key) {
                continue;
            }
            let rect = match self.atlas.get(&key, tile_cols(slot.cols), frame) {
                Some(Lookup::Hit(rect)) => rect,
                Some(Lookup::Miss(rect)) => {
                    let params = key.params(&self.fonts, cw, ch);
                    let face = self.fonts.font(key.font.font).face();
                    let tile = if key.color {
                        rasterize_color(face, key.glyph, &params)
                    } else {
                        rasterize(face, key.glyph, &params).map(|coverage| {
                            coverage
                                .into_iter()
                                .flat_map(|c| [255, 255, 255, c])
                                .collect()
                        })
                    };
                    match tile {
                        Some(tile) => {
                            self.uploads.push((rect, tile));
                            rect
                        }
                        None => {
                            self.atlas.remove(&key);
                            if self.blank.len() > 4096 {
                                self.blank.clear();
                            }
                            self.blank.insert(key);
                            continue;
                        }
                    }
                }
                None => {
                    self.dropped += 1;
                    continue;
                }
            };
            self.instances.glyph(
                [
                    (f32::from(slot.col) - OVERHANG as f32) * cw as f32,
                    top,
                    (tile_cols(slot.cols) * cw) as f32,
                    ch as f32,
                ],
                [rect.x, rect.y],
                pack(colors.fg, colors.alpha),
                key.color,
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::renderer::font::tests::fonts;
    use ratatui_core::style::Color;

    fn palette() -> Palette {
        Palette {
            table: ColorTable::SVG,
            reset_fg: [0, 0, 0],
            reset_bg: [255, 255, 255],
        }
    }

    fn cells(symbols: &[&str]) -> Vec<Cell> {
        symbols
            .iter()
            .map(|s| {
                let mut c = Cell::EMPTY;
                c.set_symbol(s);
                c
            })
            .collect()
    }

    #[test]
    fn spaces_draw_no_tile_and_letters_are_cached() {
        let mut painter = Painter::new(fonts(), BidiMode::Row, 512);
        painter.begin();
        painter.paint_row(&cells(&["a", " ", "a", "b"]), 0, &palette(), 1);
        // One upload for each distinct letter; the space is blank.
        assert_eq!(painter.uploads.len(), 2);
        assert_eq!(painter.instances.glyph_count(), 3);
        assert_eq!(painter.instances.background_count(), 4);
        painter.begin();
        painter.paint_row(&cells(&["b", "a"]), 1, &palette(), 2);
        assert!(painter.uploads.is_empty());
        assert_eq!(painter.instances.glyph_count(), 2);
    }

    #[test]
    fn hidden_text_draws_only_its_background() {
        let mut painter = Painter::new(fonts(), BidiMode::Row, 512);
        let mut row = cells(&["a"]);
        row[0].modifier = Modifier::HIDDEN | Modifier::UNDERLINED;
        painter.begin();
        painter.paint_row(&row, 0, &palette(), 1);
        assert_eq!(painter.instances.glyph_count(), 0);
        assert_eq!(painter.instances.line_count(), 0);
        assert_eq!(painter.instances.background_count(), 1);
    }

    #[test]
    fn underline_and_strike_through_spaces_too() {
        let mut painter = Painter::new(fonts(), BidiMode::Row, 512);
        let mut row = cells(&["a", " "]);
        row[0].modifier = Modifier::UNDERLINED | Modifier::CROSSED_OUT;
        row[1].modifier = Modifier::UNDERLINED;
        row[1].bg = Color::Red;
        painter.begin();
        painter.paint_row(&row, 0, &palette(), 1);
        assert_eq!(painter.instances.line_count(), 3);
    }

    #[test]
    fn a_full_atlas_drops_glyphs_instead_of_failing() {
        // Room for one tile only (three cells, with the overhang).
        let mut painter = Painter::new(fonts(), BidiMode::Row, 33);
        painter.begin();
        painter.paint_row(&cells(&["a", "b", "c"]), 0, &palette(), 1);
        assert_eq!(painter.instances.glyph_count(), 1);
        assert_eq!(painter.dropped, 2);
        // The next frame takes the old one's place.
        painter.begin();
        painter.paint_row(&cells(&["c"]), 0, &palette(), 2);
        assert_eq!(painter.dropped, 0);
        assert_eq!(painter.instances.glyph_count(), 1);
    }

    #[test]
    fn a_wide_characters_second_column_has_its_background() {
        // 中 covers two columns; the cell under its second one is empty and
        // has no background of its own. In a right-to-left row the
        // columns move, and each keeps the background of the cell it
        // belongs to.
        let mut row = cells(&["\u{5E9}", "\u{4E2D}", ""]);
        for cell in &mut row {
            cell.bg = Color::Blue;
        }
        row[2].bg = Color::Reset;
        let mut painter = Painter::new(fonts(), BidiMode::Row, 512);
        painter.begin();
        painter.paint_row(&row, 0, &palette(), 1);
        let blue = pack(ColorTable::SVG.BLUE, 255);
        assert_eq!(painter.instances.background_colors(), vec![blue, blue]);
    }
}
