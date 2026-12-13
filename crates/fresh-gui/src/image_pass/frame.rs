//! What the application hands the pass each frame: the pieces of images to
//! draw ([`GuiImage`]), on the shared [`FrameImages`], with the colors the
//! grid's cells come out in ([`Palette`]) for images under text.

use std::sync::{Arc, Mutex, MutexGuard};

use ratatui::style::Color;
use ratatui_wgpu::ColorTable;

/// Decoded pixels: RGBA, 4 bytes each, straight alpha.
pub type Pixels = Arc<dyn AsRef<[u8]> + Send + Sync>;

/// A piece of an image for a frame to draw over its cells.
#[derive(Clone)]
pub struct GuiImage {
    /// Identifies the image (not the piece): its upload is kept by this and
    /// [`Self::region`].
    pub key: u64,
    /// The whole image, `width` × `height` RGBA, straight alpha.
    pub width: u32,
    pub height: u32,
    pub pixels: Pixels,
    /// The rectangle of the image its placement shows (x, y, width,
    /// height): nothing outside it shows, not even through filtering.
    pub region: [u32; 4],
    /// Where the piece goes: left, top, right, bottom, in grid cells
    /// (fractional).
    pub dest: [f32; 4],
    /// What of the image it shows: left, top, right, bottom, in its pixels.
    pub src: [f32; 4],
    /// Shown smaller than its pixels (it needs a mip chain).
    pub minified: bool,
    /// Under text: its cells and their backgrounds.
    pub under_text: Option<UnderText>,
}

/// The cells under a piece drawn under text, with each one's background:
/// the image covers a cell's background and nothing else drawn there.
#[derive(Debug, Clone, PartialEq)]
pub struct UnderText {
    /// The first cell, and how many across.
    pub col: u16,
    pub row: u16,
    pub cols: u16,
    /// Row by row.
    pub backgrounds: Vec<Color>,
}

impl std::fmt::Debug for GuiImage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GuiImage")
            .field("key", &self.key)
            .field("size", &(self.width, self.height))
            .field("region", &self.region)
            .field("dest", &self.dest)
            .field("src", &self.src)
            .field("minified", &self.minified)
            .field("under_text", &self.under_text)
            .finish()
    }
}

impl GuiImage {
    fn same_draw(&self, other: &GuiImage) -> bool {
        self.key == other.key
            && self.region == other.region
            && self.dest == other.dest
            && self.src == other.src
            && self.minified == other.minified
            && self.under_text == other.under_text
    }

    pub(super) fn texture_key(&self) -> TextureKey {
        (self.key, self.region)
    }
}

/// Colors as the grid is drawn with them: what a cell's `Color` comes out as.
#[derive(Debug, Clone, Default)]
pub struct Palette {
    pub table: ColorTable,
    /// What `Color::Reset` backgrounds come out as.
    pub reset_bg: [u8; 3],
}

impl Palette {
    /// The RGB a cell of this color is drawn in — as `ratatui-wgpu` resolves
    /// it.
    pub fn rgb(&self, color: Color) -> [u8; 3] {
        let t = &self.table;
        match color {
            Color::Reset => self.reset_bg,
            Color::Black => t.BLACK,
            Color::Red => t.RED,
            Color::Green => t.GREEN,
            Color::Yellow => t.YELLOW,
            Color::Blue => t.BLUE,
            Color::Magenta => t.MAGENTA,
            Color::Cyan => t.CYAN,
            Color::Gray => t.GRAY,
            Color::DarkGray => t.DARKGRAY,
            Color::LightRed => t.LIGHTRED,
            Color::LightGreen => t.LIGHTGREEN,
            Color::LightYellow => t.LIGHTYELLOW,
            Color::LightBlue => t.LIGHTBLUE,
            Color::LightMagenta => t.LIGHTMAGENTA,
            Color::LightCyan => t.LIGHTCYAN,
            Color::White => t.WHITE,
            Color::Rgb(r, g, b) => [r, g, b],
            Color::Indexed(i) => xterm_256(i),
        }
    }
}

/// The xterm 256-color palette, which `ratatui-wgpu` draws indexed colors
/// in (the first 16 included, whatever its color table says).
fn xterm_256(i: u8) -> [u8; 3] {
    const BASE: [[u8; 3]; 16] = [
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
        0..=15 => BASE[usize::from(i)],
        16..=231 => {
            let i = usize::from(i - 16);
            [LEVELS[i / 36], LEVELS[(i / 6) % 6], LEVELS[i % 6]]
        }
        _ => {
            let v = 8 + 10 * (i - 232);
            [v, v, v]
        }
    }
}

/// The images the next flush draws, set by the application while it renders,
/// in the order they are drawn (lowest first).
#[derive(Debug, Default)]
pub struct FrameImages {
    /// The grid the frame was rendered for, (columns, rows).
    pub grid: (u16, u16),
    pub images: Vec<GuiImage>,
    /// How cell colors come out, for images under text.
    pub palette: Palette,
    /// The grid's size in pixels as the backend composites it (its columns
    /// and rows times the exact cell size), set by the pass.
    pub grid_px: (u32, u32),
    /// The color of the window's margin, right of and below the grid (the
    /// editor's background); `None` for the backend's reset background.
    pub(super) background: Option<Color>,
    /// Set on every change; the pass clears it once it has drawn them.
    pub(super) changed: bool,
}

impl FrameImages {
    /// Replace the frame's images (a no-op when nothing changed).
    pub fn set(&mut self, grid: (u16, u16), images: Vec<GuiImage>) {
        let same = self.grid == grid
            && self.images.len() == images.len()
            && self.images.iter().zip(&images).all(|(a, b)| a.same_draw(b));
        if !same {
            self.grid = grid;
            self.images = images;
            self.changed = true;
        }
    }

    /// The margin's color (see [`Self::background`]); a change redraws.
    pub fn set_background(&mut self, color: Option<Color>) {
        if self.background != color {
            self.background = color;
            self.changed = true;
        }
    }

    /// How cell colors come out, for images under text.
    pub fn set_palette(&mut self, palette: Palette) {
        self.palette = palette;
        self.changed = true;
    }

    /// The backend's color table changed (a theme switch); the reset
    /// background stays as the backend resolved it.
    pub fn set_color_table(&mut self, table: ColorTable) {
        self.palette.table = table;
        self.changed = true;
    }

    /// The exact cell size in pixels, once the backend has a grid.
    pub fn cell_px(&self, cols: u16, rows: u16) -> Option<(u16, u16)> {
        let (w, h) = self.grid_px;
        if cols == 0 || rows == 0 || w == 0 || h == 0 {
            return None;
        }
        let cw = u16::try_from(w / u32::from(cols)).ok()?;
        let ch = u16::try_from(h / u32::from(rows)).ok()?;
        (cw > 0 && ch > 0).then_some((cw, ch))
    }
}

pub type SharedFrameImages = Arc<Mutex<FrameImages>>;

/// The frame's images, even if a panic poisoned the lock: they are plain
/// data, whole between calls.
pub fn lock(shared: &SharedFrameImages) -> MutexGuard<'_, FrameImages> {
    shared.lock().unwrap_or_else(|e| e.into_inner())
}

/// An image (a rectangle of it) by its key and the rectangle.
pub(super) type TextureKey = (u64, [u32; 4]);

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn colors_resolve_as_the_grid_draws_them() {
        let palette = Palette {
            table: ColorTable {
                WHITE: [230, 230, 230],
                ..ColorTable::default()
            },
            reset_bg: [1, 2, 3],
        };
        assert_eq!(palette.rgb(Color::Reset), [1, 2, 3]);
        assert_eq!(palette.rgb(Color::White), [230, 230, 230]);
        assert_eq!(palette.rgb(Color::Rgb(9, 8, 7)), [9, 8, 7]);
        assert_eq!(palette.rgb(Color::Indexed(1)), [0x80, 0, 0]);
        assert_eq!(
            palette.rgb(Color::Indexed(16 + 36 + 6 + 1)),
            [0x5f, 0x5f, 0x5f]
        );
        assert_eq!(palette.rgb(Color::Indexed(255)), [0xee, 0xee, 0xee]);
    }

    #[test]
    fn the_exact_cell_size_comes_from_the_grid() {
        let frame = FrameImages {
            grid_px: (14 * 80, 24 * 25),
            ..FrameImages::default()
        };
        assert_eq!(frame.cell_px(80, 25), Some((14, 24)));
        assert_eq!(frame.cell_px(0, 25), None);
    }
}
