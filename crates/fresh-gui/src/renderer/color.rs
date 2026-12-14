//! Colors: what a cell's [`Color`]s and modifiers come out as.
//!
//! Pure functions, no GPU: [`ColorTable::resolve`] turns a ratatui color into
//! RGB, and [`CellColors::of`] works out a cell's foreground, background,
//! underline color and opacity the way the grid draws them.

use ratatui_core::buffer::Cell;
use ratatui_core::style::{Color, Modifier};

/// An RGB triple, 8 bits a channel, in the encoding the grid is drawn in
/// (sRGB values, blended as they are).
pub type Rgb = [u8; 3];

/// The RGB values of the 16 named ANSI colors.
///
/// [`Color::Indexed`] colors do not go through this table: all 256 are the
/// xterm palette ([`indexed_rgb`]), the first 16 included.
#[allow(non_snake_case)]
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct ColorTable {
    pub BLACK: Rgb,
    pub RED: Rgb,
    pub GREEN: Rgb,
    pub YELLOW: Rgb,
    pub BLUE: Rgb,
    pub MAGENTA: Rgb,
    pub CYAN: Rgb,
    pub GRAY: Rgb,
    pub DARKGRAY: Rgb,
    pub LIGHTRED: Rgb,
    pub LIGHTGREEN: Rgb,
    pub LIGHTYELLOW: Rgb,
    pub LIGHTBLUE: Rgb,
    pub LIGHTMAGENTA: Rgb,
    pub LIGHTCYAN: Rgb,
    pub WHITE: Rgb,
}

impl ColorTable {
    /// The table a [`Builder`](super::Builder) starts with: the SVG color
    /// keywords of the same names.
    pub const SVG: ColorTable = ColorTable {
        BLACK: [0, 0, 0],
        RED: [255, 0, 0],
        GREEN: [0, 128, 0],
        YELLOW: [255, 255, 0],
        BLUE: [0, 0, 255],
        MAGENTA: [255, 0, 255],
        CYAN: [0, 255, 255],
        GRAY: [128, 128, 128],
        DARKGRAY: [169, 169, 169],
        LIGHTRED: [240, 128, 128],
        LIGHTGREEN: [144, 238, 144],
        LIGHTYELLOW: [255, 255, 224],
        LIGHTBLUE: [173, 216, 230],
        LIGHTMAGENTA: [255, 128, 255],
        LIGHTCYAN: [224, 255, 255],
        WHITE: [255, 255, 255],
    };

    /// The RGB `color` is drawn in; `reset` for [`Color::Reset`].
    pub fn resolve(&self, color: Color, reset: Rgb) -> Rgb {
        match color {
            Color::Reset => reset,
            Color::Black => self.BLACK,
            Color::Red => self.RED,
            Color::Green => self.GREEN,
            Color::Yellow => self.YELLOW,
            Color::Blue => self.BLUE,
            Color::Magenta => self.MAGENTA,
            Color::Cyan => self.CYAN,
            Color::Gray => self.GRAY,
            Color::DarkGray => self.DARKGRAY,
            Color::LightRed => self.LIGHTRED,
            Color::LightGreen => self.LIGHTGREEN,
            Color::LightYellow => self.LIGHTYELLOW,
            Color::LightBlue => self.LIGHTBLUE,
            Color::LightMagenta => self.LIGHTMAGENTA,
            Color::LightCyan => self.LIGHTCYAN,
            Color::White => self.WHITE,
            Color::Rgb(r, g, b) => [r, g, b],
            Color::Indexed(i) => indexed_rgb(i),
        }
    }
}

/// The xterm 256-color palette: the 16 system colors (VGA-like), the
/// 6×6×6 cube and the 24 grays.
pub const fn indexed_rgb(i: u8) -> Rgb {
    const SYSTEM: [Rgb; 16] = [
        [0x00, 0x00, 0x00],
        [0x80, 0x00, 0x00],
        [0x00, 0x80, 0x00],
        [0x80, 0x80, 0x00],
        [0x00, 0x00, 0x80],
        [0x80, 0x00, 0x80],
        [0x00, 0x80, 0x80],
        [0xc0, 0xc0, 0xc0],
        [0x80, 0x80, 0x80],
        [0xff, 0x00, 0x00],
        [0x00, 0xff, 0x00],
        [0xff, 0xff, 0x00],
        [0x00, 0x00, 0xff],
        [0xff, 0x00, 0xff],
        [0x00, 0xff, 0xff],
        [0xff, 0xff, 0xff],
    ];
    const LEVELS: [u8; 6] = [0x00, 0x5f, 0x87, 0xaf, 0xd7, 0xff];
    match i {
        0..=15 => SYSTEM[i as usize],
        16..=231 => {
            let i = (i - 16) as usize;
            [LEVELS[i / 36], LEVELS[(i / 6) % 6], LEVELS[i % 6]]
        }
        _ => {
            let v = 8 + 10 * (i - 232);
            [v, v, v]
        }
    }
}

/// How a cell is painted: resolved from its colors and modifiers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct CellColors {
    /// Its text, underline and strike-through.
    pub fg: Rgb,
    /// Its background (always opaque).
    pub bg: Rgb,
    /// Its underline: the cell's underline color, or `fg` when that is
    /// [`Color::Reset`].
    pub underline: Rgb,
    /// The opacity of its text and lines: 0 for [`Modifier::HIDDEN`], 127
    /// for [`Modifier::DIM`], else 255.
    pub alpha: u8,
}

impl CellColors {
    /// `cell`'s colors with `table`, [`Color::Reset`] being `reset_fg` and
    /// `reset_bg`. [`Modifier::REVERSED`] swaps the two, resets included.
    pub fn of(cell: &Cell, table: &ColorTable, reset_fg: Rgb, reset_bg: Rgb) -> Self {
        let (fg, bg) = if cell.modifier.contains(Modifier::REVERSED) {
            (
                table.resolve(cell.bg, reset_bg),
                table.resolve(cell.fg, reset_fg),
            )
        } else {
            (
                table.resolve(cell.fg, reset_fg),
                table.resolve(cell.bg, reset_bg),
            )
        };
        let underline = table.resolve(cell.underline_color, fg);
        let alpha = if cell.modifier.contains(Modifier::HIDDEN) {
            0
        } else if cell.modifier.contains(Modifier::DIM) {
            127
        } else {
            255
        };
        Self {
            fg,
            bg,
            underline,
            alpha,
        }
    }
}

/// `rgb` and `alpha` as the GPU reads them: R in the high byte.
pub(crate) fn pack(rgb: Rgb, alpha: u8) -> u32 {
    u32::from_be_bytes([rgb[0], rgb[1], rgb[2], alpha])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn indexed_palette_matches_xterm() {
        assert_eq!(indexed_rgb(1), [0x80, 0, 0]);
        assert_eq!(indexed_rgb(15), [0xff, 0xff, 0xff]);
        assert_eq!(indexed_rgb(16), [0, 0, 0]);
        assert_eq!(indexed_rgb(17), [0, 0, 0x5f]);
        assert_eq!(indexed_rgb(21), [0, 0, 0xff]);
        assert_eq!(indexed_rgb(22), [0, 0x5f, 0]);
        assert_eq!(indexed_rgb(196), [0xff, 0, 0]);
        assert_eq!(indexed_rgb(231), [0xff, 0xff, 0xff]);
        assert_eq!(indexed_rgb(232), [8, 8, 8]);
        assert_eq!(indexed_rgb(244), [0x80, 0x80, 0x80]);
        assert_eq!(indexed_rgb(255), [0xee, 0xee, 0xee]);
    }

    #[test]
    fn named_colors_use_the_table_and_indexed_do_not() {
        let mut table = ColorTable::SVG;
        table.RED = [1, 2, 3];
        assert_eq!(table.resolve(Color::Red, [9, 9, 9]), [1, 2, 3]);
        assert_eq!(table.resolve(Color::Indexed(1), [9, 9, 9]), [0x80, 0, 0]);
        assert_eq!(table.resolve(Color::Reset, [9, 9, 9]), [9, 9, 9]);
        assert_eq!(table.resolve(Color::Rgb(4, 5, 6), [9, 9, 9]), [4, 5, 6]);
    }

    fn cell(fg: Color, bg: Color, modifier: Modifier) -> Cell {
        let mut cell = Cell::new("x");
        cell.fg = fg;
        cell.bg = bg;
        cell.modifier = modifier;
        cell
    }

    #[test]
    fn reset_colors_and_reverse() {
        let table = ColorTable::SVG;
        let (rfg, rbg) = ([10, 10, 10], [200, 200, 200]);
        let plain = CellColors::of(
            &cell(Color::Reset, Color::Reset, Modifier::empty()),
            &table,
            rfg,
            rbg,
        );
        assert_eq!((plain.fg, plain.bg, plain.alpha), (rfg, rbg, 255));
        let reversed = CellColors::of(
            &cell(Color::Reset, Color::Blue, Modifier::REVERSED),
            &table,
            rfg,
            rbg,
        );
        assert_eq!(reversed.fg, table.BLUE);
        assert_eq!(reversed.bg, rfg);
        // The underline follows the (reversed) text.
        assert_eq!(reversed.underline, table.BLUE);
    }

    #[test]
    fn hidden_and_dim_set_the_text_opacity() {
        let table = ColorTable::SVG;
        let of = |m| CellColors::of(&cell(Color::Red, Color::Reset, m), &table, [0; 3], [0; 3]);
        assert_eq!(of(Modifier::HIDDEN).alpha, 0);
        assert_eq!(of(Modifier::DIM).alpha, 127);
        assert_eq!(of(Modifier::HIDDEN | Modifier::DIM).alpha, 0);
        assert_eq!(of(Modifier::BOLD).alpha, 255);
    }

    #[test]
    fn underline_color_when_set() {
        let table = ColorTable::SVG;
        let mut c = cell(Color::Red, Color::Reset, Modifier::UNDERLINED);
        c.underline_color = Color::Rgb(0, 200, 0);
        let colors = CellColors::of(&c, &table, [0; 3], [0; 3]);
        assert_eq!(colors.fg, table.RED);
        assert_eq!(colors.underline, [0, 200, 0]);
    }

    #[test]
    fn packing_puts_red_high() {
        assert_eq!(pack([0x11, 0x22, 0x33], 0x44), 0x1122_3344);
    }
}
