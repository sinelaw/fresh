//! Images programs transmitted, and the pieces of them a frame draws.

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

/// Raw data at least this large is compressed on a thread of its own
/// ([`ImageData::compress_in_background`]); smaller takes well under a
/// millisecond.
const COMPRESS_IN_BACKGROUND_BYTES: usize = 1 << 20;

static NEXT_IMAGE_KEY: AtomicU64 = AtomicU64::new(1);

/// One image a program transmitted, as it sent it.
pub struct ImageData {
    key: u64,
    /// 24 (RGB), 32 (RGBA) or 100 (PNG).
    pub format: u32,
    /// Size in pixels.
    pub width: u32,
    pub height: u32,
    /// The data, base64-decoded (and inflated, if it was compressed).
    pub bytes: Vec<u8>,
    decoded: OnceLock<Option<Arc<Rgba>>>,
    /// See [`Self::compressed`].
    compressed: OnceLock<Option<Vec<u8>>>,
    /// A thread is making the compressed copy ([`Self::compress_in_background`]).
    compressing: AtomicBool,
    /// Scaled renditions, for backends that draw the pixels themselves.
    pub(crate) renditions: Mutex<Vec<(RenditionKey, Arc<Vec<u8>>)>>,
}

/// What a scaled rendition was made for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct RenditionKey {
    pub kind: u8,
    pub grid: (u16, u16),
    pub src: [u32; 4],
    pub part: [u16; 4],
    pub cell: (u16, u16),
    pub laid_out_cell: (u16, u16),
}

/// Decoded pixels, 4 bytes (RGBA) each.
pub struct Rgba {
    pub width: u32,
    pub height: u32,
    pub pixels: Vec<u8>,
}

impl AsRef<[u8]> for Rgba {
    fn as_ref(&self) -> &[u8] {
        &self.pixels
    }
}

/// Where a piece of a placement goes on screen and what of its image it
/// shows, for a frontend that scales and crops the image itself
/// ([`ImageDraw::screen_quad`]).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ScreenQuad {
    /// Left, top, right, bottom, in screen cells (fractional: the image may
    /// start or end inside a cell).
    pub dest: [f64; 4],
    /// Left, top, right, bottom, in pixels of the whole image.
    pub src: [f64; 4],
}

impl std::fmt::Debug for ImageData {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ImageData")
            .field("key", &self.key)
            .field("format", &self.format)
            .field("size", &(self.width, self.height))
            .field("bytes", &self.bytes.len())
            .finish()
    }
}

impl ImageData {
    pub(crate) fn new(format: u32, width: u32, height: u32, bytes: Vec<u8>) -> Self {
        Self {
            key: NEXT_IMAGE_KEY.fetch_add(1, Ordering::Relaxed),
            format,
            width,
            height,
            bytes,
            decoded: OnceLock::new(),
            compressed: OnceLock::new(),
            compressing: AtomicBool::new(false),
            renditions: Mutex::new(Vec::new()),
        }
    }

    /// Unique across the process: the identity an outer terminal knows this
    /// image by.
    pub fn key(&self) -> u64 {
        self.key
    }

    /// The memory the image can take: its data, once drawn its decoded
    /// pixels, and once sent to an outer kitty its compressed copy (each kept
    /// for as long as the image is). What a terminal's image quota counts, so
    /// a small PNG of a huge image is charged for what it decodes to.
    ///
    /// A fixed function of the image, never of which of those exist yet, so
    /// the quota adds and subtracts the same amount for it.
    pub fn footprint(&self) -> usize {
        let pixels = u64::from(self.width) * u64::from(self.height);
        // An image too large to decode never is.
        let pixels = if pixels > super::render::MAX_DECODED_PIXELS {
            0
        } else {
            pixels * 4
        };
        // The compressed copy is kept only when smaller than the data.
        let compressed = if self.format == 100 {
            0
        } else {
            self.bytes.len()
        };
        self.bytes
            .len()
            .saturating_add(compressed)
            .saturating_add(usize::try_from(pixels).unwrap_or(usize::MAX))
    }

    /// The data zlib-compressed, for sending to an outer kitty (`o=z`): made
    /// once, on first use, and kept. `None` for a PNG, which is compressed
    /// already, and for data compressing does not make smaller; send the
    /// data as it is then.
    ///
    /// Derived from `bytes`, which never change, so it can't go stale.
    pub fn compressed(&self) -> Option<&[u8]> {
        self.compressed
            .get_or_init(|| {
                if self.format == 100 {
                    return None;
                }
                let z = super::zlib::compress(&self.bytes);
                (z.len() < self.bytes.len()).then_some(z)
            })
            .as_deref()
    }

    /// Whether [`Self::compressed`] is already answered, or cheap to
    /// answer: a PNG, small data, or a copy already made. A large image's
    /// copy is made by [`Self::compress_in_background`].
    pub fn compressed_ready(&self) -> bool {
        self.format == 100
            || self.bytes.len() < COMPRESS_IN_BACKGROUND_BYTES
            || self.compressed.get().is_some()
    }

    /// Make the compressed copy on a thread of its own, unless it is ready
    /// or being made: compressing a document page takes about 10 ms, too
    /// long for a frame. The thread holds its own reference; whichever of it
    /// and a frame asks first makes the copy, and the other gets the same
    /// one. If no thread can be started, nothing is made here, and a frame
    /// that shows the image makes it then.
    pub fn compress_in_background(self: &Arc<Self>) {
        if self.compressed_ready() || self.compressing.swap(true, Ordering::AcqRel) {
            return;
        }
        let image = Arc::clone(self);
        let spawned = std::thread::Builder::new()
            .name("kitty-compress".into())
            .spawn(move || {
                image.compressed();
            });
        if spawned.is_err() {
            self.compressing.store(false, Ordering::Release);
        }
    }

    /// What the image takes on an outer terminal: its pixels, as RGBA.
    pub fn pixel_bytes(&self) -> usize {
        (self.width as usize)
            .saturating_mul(self.height as usize)
            .saturating_mul(4)
    }

    /// The pixels, decoded once on first use; `None` if they don't decode.
    pub fn decoded(&self) -> Option<Arc<Rgba>> {
        self.decoded
            .get_or_init(|| super::render::decode(self).map(Arc::new))
            .clone()
    }
}

/// A piece of a placement for a frame to draw: which part of the placement's
/// cell grid, at which cell of the terminal's screen.
#[derive(Debug, Clone)]
pub struct ImageDraw {
    pub image: Arc<ImageData>,
    /// Identifies the placement within its terminal, stable across frames.
    pub placement: u32,
    /// The placement's size in cells.
    pub grid: (u16, u16),
    /// The source rectangle of the image it shows, in pixels.
    pub src: [u32; 4],
    /// The part of the grid shown: first column, first row, columns, rows.
    pub part: [u16; 4],
    /// The screen cell (column, row) of the part's top-left; may lie off
    /// screen before [`Self::clip`].
    pub at: (i32, i32),
    /// Stacking: negative draws under text.
    pub z: i32,
    /// Pixel offset of the image within its first cell.
    pub offset: (u32, u32),
    /// How the image is sized to the placement's cells.
    pub fit: Fit,
    /// Shown by the program's own Unicode placeholder cells (a virtual
    /// placement), which an outer kitty can draw itself.
    pub placeholder: bool,
    /// The cell size in pixels the placement's footprint ([`Self::grid`])
    /// was worked out with. The footprint stays when the cell size changes
    /// (the outer terminal's font did), as kitty keeps a placement's cells
    /// when its own font changes: the image is scaled to fit them.
    pub laid_out_cell: (u16, u16),
}

impl ImageDraw {
    /// The part that falls within a `cols` × `rows` screen, if any.
    pub fn clip(&self, cols: u16, rows: u16) -> Option<ImageDraw> {
        // In i64: `at` comes from a program's offsets and may be anywhere.
        let [c0, r0, w, h] = self.part.map(i64::from);
        let (x, y) = (i64::from(self.at.0), i64::from(self.at.1));
        let left = (-x).max(0);
        let top = (-y).max(0);
        let right = (x + w).min(i64::from(cols)) - x;
        let bottom = (y + h).min(i64::from(rows)) - y;
        if right <= left || bottom <= top {
            return None;
        }
        let mut out = self.clone();
        out.part = [
            (c0 + left) as u16,
            (r0 + top) as u16,
            (right - left) as u16,
            (bottom - top) as u16,
        ];
        out.at = ((x + left) as i32, (y + top) as i32);
        Some(out)
    }

    /// How much bigger `cell` is than the cell the placement was laid out
    /// with, across and down.
    pub fn relaid(&self, cell: (u16, u16)) -> (f64, f64) {
        let (lw, lh) = self.laid_out_cell;
        if lw == 0 || lh == 0 {
            return (1.0, 1.0);
        }
        (
            f64::from(cell.0) / f64::from(lw),
            f64::from(cell.1) / f64::from(lh),
        )
    }

    /// A whole placement made at most `cols` wide: one wider is scaled down
    /// to `cols`, its height following, so all of it shows rather than its
    /// left part. Its rows are those its image takes at that width.
    pub fn narrowed(&self, cols: u16) -> ImageDraw {
        let cols = cols.max(1);
        if self.grid.0 <= cols || !self.is_whole() {
            return self.clone();
        }
        let (cw, ch) = (
            u64::from(self.laid_out_cell.0.max(1)),
            u64::from(self.laid_out_cell.1.max(1)),
        );
        let (w, h) = (u64::from(self.src[2].max(1)), u64::from(self.src[3]));
        let rows = (u64::from(cols) * cw * h)
            .div_ceil(w)
            .div_ceil(ch)
            .clamp(1, u64::from(u16::MAX)) as u16;
        let mut out = self.clone();
        out.grid = (cols, rows);
        out.part = [0, 0, cols, rows];
        out.fit = Fit::Width;
        out.offset = (0, 0);
        out
    }

    /// Whether this is the whole placement.
    pub fn is_whole(&self) -> bool {
        self.part == [0, 0, self.grid.0, self.grid.1]
    }

    /// Screen pixels per source pixel, across and down, for `cell`-sized
    /// cells — as kitty sizes a placement.
    pub fn scale(&self, cell: (u16, u16)) -> (f64, f64) {
        let (w, h) = (f64::from(self.src[2].max(1)), f64::from(self.src[3].max(1)));
        let across = f64::from(self.grid.0) * f64::from(cell.0) / w;
        let down = f64::from(self.grid.1) * f64::from(cell.1) / h;
        match self.fit {
            // Laid out with another cell size (the outer font changed since):
            // it keeps its cells, as kitty keeps a placement's on a font
            // change, at its own aspect, as large as fits in them — the
            // size an outer kitty draws given the one side that binds.
            Fit::Natural | Fit::Width | Fit::Height if self.laid_out_cell != cell => {
                let k = across.min(down);
                (k, k)
            }
            Fit::Natural => (1.0, 1.0),
            Fit::Width => (across, across),
            Fit::Height => (down, down),
            Fit::Stretch => (across, down),
            Fit::Contain => {
                let s = across.min(down);
                (s, s)
            }
        }
    }

    /// Where the image's top-left is within the placement, in pixels: the
    /// program's offset, or centered in the cells when it is fitted inside
    /// them ([`Fit::Contain`]).
    pub fn origin(&self, cell: (u16, u16)) -> (f64, f64) {
        if self.fit != Fit::Contain {
            let (kx, ky) = self.relaid(cell);
            return (f64::from(self.offset.0) * kx, f64::from(self.offset.1) * ky);
        }
        let (k, _) = self.scale(cell);
        let gw = f64::from(self.grid.0) * f64::from(cell.0);
        let gh = f64::from(self.grid.1) * f64::from(cell.1);
        (
            ((gw - f64::from(self.src[2]) * k) / 2.0).max(0.0),
            ((gh - f64::from(self.src[3]) * k) / 2.0).max(0.0),
        )
    }

    /// The part as a quad for a frontend that scales and crops on its own:
    /// the image as kitty sizes it within the placement ([`Self::scale`],
    /// [`Self::origin`]), cut to the part's cells. The same mapping as the
    /// pixels `render` rasterizes, without rasterizing. `None` when the
    /// part shows only the space beside the image.
    pub fn screen_quad(&self, cell: (u16, u16)) -> Option<ScreenQuad> {
        let [sx, sy, sw, sh] = self.src.map(f64::from);
        if sw <= 0.0 || sh <= 0.0 || cell.0 == 0 || cell.1 == 0 {
            return None;
        }
        let (kx, ky) = self.scale(cell);
        if kx <= 0.0 || ky <= 0.0 {
            return None;
        }
        let (cw, ch) = (f64::from(cell.0), f64::from(cell.1));
        let (ox, oy) = self.origin(cell);
        // In pixels from the placement's top-left: the image, and the part.
        let [c0, r0, cols, rows] = self.part.map(f64::from);
        let (px0, py0) = (c0 * cw, r0 * ch);
        let x0 = ox.max(px0);
        let y0 = oy.max(py0);
        let x1 = (ox + sw * kx).min(px0 + cols * cw);
        let y1 = (oy + sh * ky).min(py0 + rows * ch);
        if x1 <= x0 || y1 <= y0 {
            return None;
        }
        let (ax, ay) = (f64::from(self.at.0), f64::from(self.at.1));
        Some(ScreenQuad {
            dest: [
                ax + (x0 - px0) / cw,
                ay + (y0 - py0) / ch,
                ax + (x1 - px0) / cw,
                ay + (y1 - py0) / ch,
            ],
            src: [
                sx + (x0 - ox) / kx,
                sy + (y0 - oy) / ky,
                sx + (x1 - ox) / kx,
                sy + (y1 - oy) / ky,
            ],
        })
    }

    /// The source rectangle (pixels) the part shows. `None` when the part
    /// shows only the space beside the image.
    pub fn part_source(&self, cell: (u16, u16)) -> Option<[u32; 4]> {
        let [sx, sy, sw, sh] = self.src;
        if sw == 0 || sh == 0 {
            return None;
        }
        let (kx, ky) = self.scale(cell);
        let (cw, ch) = (f64::from(cell.0), f64::from(cell.1));
        let (ox, oy) = self.origin(cell);
        let [c0, r0, w, h] = self.part.map(f64::from);
        let (sw, sh) = (f64::from(sw), f64::from(sh));
        let x0 = ((c0 * cw - ox) / kx).floor().clamp(0.0, sw);
        let y0 = ((r0 * ch - oy) / ky).floor().clamp(0.0, sh);
        let x1 = (((c0 + w) * cw - ox) / kx).ceil().clamp(0.0, sw);
        let y1 = (((r0 + h) * ch - oy) / ky).ceil().clamp(0.0, sh);
        if x1 <= x0 || y1 <= y0 {
            return None;
        }
        Some([
            sx + x0 as u32,
            sy + y0 as u32,
            (x1 - x0) as u32,
            (y1 - y0) as u32,
        ])
    }
}

/// How a placement's image is sized to its cells, as the program asked.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Fit {
    /// No size given: drawn at its own pixel size.
    Natural,
    /// Columns given: scaled to that width, the height following.
    Width,
    /// Rows given: scaled to that height, the width following.
    Height,
    /// Both given: stretched to fill them.
    Stretch,
    /// Fitted inside the cells keeping its aspect ratio, centered — how
    /// kitty fills a virtual placement's Unicode placeholders.
    Contain,
}

impl Fit {
    /// The fit for a placement given `columns` and `rows` (0 = not given).
    pub fn of(columns: u32, rows: u32) -> Self {
        match (columns, rows) {
            (0, 0) => Self::Natural,
            (_, 0) => Self::Width,
            (0, _) => Self::Height,
            _ => Self::Stretch,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_placement_too_wide_is_narrowed_whole() {
        // 1000x1500 px laid out in 32x20 cells of 13x30: too wide for 31.
        let draw = ImageDraw {
            image: Arc::new(ImageData::new(100, 1000, 1500, vec![0; 8])),
            placement: 1,
            grid: (32, 20),
            src: [0, 0, 1000, 1500],
            part: [0, 0, 32, 20],
            at: (0, 0),
            z: 0,
            offset: (0, 0),
            fit: Fit::Width,
            placeholder: false,
            laid_out_cell: (13, 30),
        };
        let n = draw.narrowed(31);
        // 31 x 13 = 403 px wide, so 604.5 px tall: 21 rows.
        assert_eq!(
            (n.grid, n.part, n.fit),
            ((31, 21), [0, 0, 31, 21], Fit::Width)
        );
        // 20 columns: 260 x 390 px, 13 rows.
        assert_eq!(draw.narrowed(20).grid, (20, 13));
        // One that fits is as it was.
        assert_eq!(draw.narrowed(40).grid, (32, 20));
    }

    #[test]
    fn an_image_is_charged_for_the_pixels_it_decodes_to() {
        // A small PNG of a large image costs what it decodes to.
        let png = ImageData::new(100, 4096, 4096, vec![0; 100]);
        assert_eq!(png.footprint(), 100 + 4096 * 4096 * 4);
        // One too large to ever decode costs only its data.
        let huge = ImageData::new(100, 100_000, 100_000, vec![0; 100]);
        assert_eq!(huge.footprint(), 100);
        // Raw pixels: the data, a compressed copy at most as large, and the
        // decoded pixels; the same before and after the copy is made.
        let raw = ImageData::new(32, 16, 16, vec![7; 16 * 16 * 4]);
        let before = raw.footprint();
        assert_eq!(before, 3 * 16 * 16 * 4);
        raw.compressed();
        assert_eq!(raw.footprint(), before);
    }

    #[test]
    fn compressed_data_is_kept_only_when_smaller() {
        let flat = ImageData::new(32, 64, 64, vec![9; 64 * 64 * 4]);
        let z = flat.compressed().expect("flat pixels compress");
        assert!(z.len() < flat.bytes.len());
        assert_eq!(
            super::super::zlib::decompress(z, flat.bytes.len()).unwrap(),
            flat.bytes
        );
        // Made once: the same bytes every time.
        assert_eq!(flat.compressed().unwrap().as_ptr(), z.as_ptr());
        // Too small to gain anything, and a PNG: sent as they are.
        assert!(ImageData::new(24, 1, 1, vec![1, 2, 3])
            .compressed()
            .is_none());
        assert!(ImageData::new(100, 1, 1, vec![0; 64])
            .compressed()
            .is_none());
    }

    /// A natural-size placement keeps its cells when the cell size changes:
    /// its image is scaled with the cells, and a part shows the same pixels.
    #[test]
    fn a_natural_size_image_scales_with_the_cells() {
        let draw = ImageDraw {
            image: Arc::new(ImageData::new(100, 100, 40, Vec::new())),
            placement: 1,
            grid: (10, 2),
            src: [0, 0, 100, 40],
            part: [5, 0, 5, 2],
            at: (0, 0),
            z: 0,
            offset: (4, 0),
            fit: Fit::Natural,
            placeholder: false,
            laid_out_cell: (10, 20),
        };
        assert_eq!(draw.scale((10, 20)), (1.0, 1.0));
        assert_eq!(draw.scale((5, 10)), (0.5, 0.5));
        assert_eq!(draw.origin((5, 10)), (2.0, 0.0));
        // Not a whole number of cells (15×5 px in 2×1 cells of 10×20): at
        // its own aspect, as large as fits — not stretched to the cells.
        let small = ImageDraw {
            src: [0, 0, 15, 5],
            grid: (2, 1),
            part: [0, 0, 2, 1],
            offset: (0, 0),
            ..draw.clone()
        };
        assert_eq!(small.scale((5, 10)), (10.0 / 15.0, 10.0 / 15.0));
        assert_eq!(
            draw.part_source((5, 10)),
            draw.part_source((10, 20)),
            "the same pixels in the same cells"
        );
    }

    #[test]
    fn clipping_and_source_of_a_part() {
        let image = Arc::new(ImageData::new(100, 100, 40, Vec::new()));
        let draw = ImageDraw {
            image,
            placement: 1,
            grid: (10, 2),
            src: [0, 0, 100, 40],
            part: [0, 0, 10, 2],
            at: (-3, 5),
            z: 0,
            offset: (0, 0),
            fit: Fit::Stretch,
            placeholder: false,
            laid_out_cell: (10, 20),
        };
        let clipped = draw.clip(5, 6).unwrap();
        assert_eq!(clipped.part, [3, 0, 5, 1]);
        assert_eq!(clipped.at, (0, 5));
        // 10x20 cells, the image fills 10x2 cells exactly (100x40 px).
        assert_eq!(clipped.part_source((10, 20)), Some([30, 0, 50, 20]));
        assert!(draw.clip(5, 5).is_none());
        assert!(draw.is_whole());
        // As a quad: the same pixels, over the part's cells.
        assert_eq!(
            clipped.screen_quad((10, 20)),
            Some(ScreenQuad {
                dest: [0.0, 5.0, 5.0, 6.0],
                src: [30.0, 0.0, 80.0, 20.0],
            })
        );
    }

    fn quad_draw(src: [u32; 4], grid: (u16, u16), fit: Fit) -> ImageDraw {
        ImageDraw {
            image: Arc::new(ImageData::new(100, src[2], src[3], Vec::new())),
            placement: 1,
            grid,
            src,
            part: [0, 0, grid.0, grid.1],
            at: (2, 3),
            z: 0,
            offset: (0, 0),
            fit,
            placeholder: false,
            laid_out_cell: (10, 20),
        }
    }

    /// A quad covers the image, not the whole cells: one smaller than its
    /// cells ends inside them, and one fitted inside them is centered.
    #[test]
    fn a_quad_covers_only_the_image() {
        let natural = quad_draw([0, 0, 15, 5], (2, 1), Fit::Natural);
        assert_eq!(
            natural.screen_quad((10, 20)),
            Some(ScreenQuad {
                dest: [2.0, 3.0, 3.5, 3.25],
                src: [0.0, 0.0, 15.0, 5.0],
            })
        );
        // 100×40 in 10×10 cells of 10×20 (100×200 px): centered down.
        let contain = quad_draw([0, 0, 100, 40], (10, 10), Fit::Contain);
        assert_eq!(
            contain.screen_quad((10, 20)),
            Some(ScreenQuad {
                dest: [2.0, 7.0, 12.0, 9.0],
                src: [0.0, 0.0, 100.0, 40.0],
            })
        );
        // Its top rows show only the space above the image.
        let above = ImageDraw {
            part: [0, 0, 10, 2],
            ..contain.clone()
        };
        assert_eq!(above.screen_quad((10, 20)), None);
        // The row the image starts in, cut at its bottom edge.
        let middle = ImageDraw {
            part: [0, 4, 10, 1],
            at: (2, 7),
            ..contain
        };
        assert_eq!(
            middle.screen_quad((10, 20)),
            Some(ScreenQuad {
                dest: [2.0, 7.0, 12.0, 8.0],
                src: [0.0, 0.0, 100.0, 20.0],
            })
        );
    }

    /// The source rectangle is offset by the placement's own source origin,
    /// and scales with the cells when the image is stretched over them.
    #[test]
    fn a_quad_of_a_stretched_source_rectangle() {
        let mut d = quad_draw([0, 0, 200, 100], (4, 2), Fit::Stretch);
        d.src = [50, 20, 100, 40]; // a 100×40 rectangle of the image
        d.part = [1, 1, 2, 1];
        // 4×2 cells of 10×20 = 40×40 px for 100×40 src px: 0.4 × 1.0.
        assert_eq!(
            d.screen_quad((10, 20)),
            Some(ScreenQuad {
                dest: [2.0, 3.0, 4.0, 4.0],
                src: [75.0, 40.0, 125.0, 60.0],
            })
        );
    }
}
