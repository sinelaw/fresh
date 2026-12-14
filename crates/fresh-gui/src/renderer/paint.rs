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

        for slot in &self.layout.slots {
            let rect = [
                f32::from(slot.col) * cw as f32,
                top,
                f32::from(slot.cols) * cw as f32,
                ch as f32,
            ];
            // A cell's background goes where its text goes: bidi reorders
            // cells with their attributes, as a terminal does.
            let colors = self.colors[slot.cell];
            self.instances.background(rect, pack(colors.bg, 255));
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
    fn backgrounds_go_with_their_cells_when_bidi_reorders() {
        // ש (red) then 中 (blue, two columns): the row is right to left, so
        // 中 is drawn in columns 0-1 and ש in column 2, each on its own
        // background (the cell under 中's second column has none).
        let mut row = cells(&["\u{5E9}", "\u{4E2D}", ""]);
        row[0].bg = Color::Red;
        row[1].bg = Color::Blue;
        let mut painter = Painter::new(fonts(), BidiMode::Row, 512);
        painter.begin();
        painter.paint_row(&row, 0, &palette(), 1);
        let (red, blue) = (
            pack(ColorTable::SVG.RED, 255),
            pack(ColorTable::SVG.BLUE, 255),
        );
        assert_eq!(
            painter.instances.backgrounds(),
            vec![([0.0, 22.0], blue), ([22.0, 11.0], red)]
        );
    }
}
