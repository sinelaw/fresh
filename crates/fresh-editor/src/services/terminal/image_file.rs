//! Image files as pictures, read by the editor itself: what a picture of
//! an image is kept as ([`CapturedImage`], as a program's picture is), its
//! size in cells, and the limits on reading and decoding one. PNG always;
//! GIF, JPEG, WebP and BMP with the `image-formats` feature, decoded only
//! through [`crate::services::image_decode`].

use super::capture::CapturedImage;
use super::graphics::image::{Fit, ImageData, Rgba};
use super::graphics::ImageDraw;

/// The largest image file [`load_image`] reads.
const MAX_IMAGE_BYTES: u64 = 64 << 20;

/// An image file as a picture, at most `cols` × `rows` cells of `cell`
/// pixels: at its own pixel size when it fits, else scaled down to fit,
/// keeping its aspect. What [`capture`](super::capture::capture) keeps of a
/// program that shows the file with `kitten icat --place {cols}x{rows}@0x0`,
/// without running one:
/// an image a Markdown document shows, an image file opened (a plugin's
/// `loadImageFile`), or the PNG a program writes its drawing to (a formula
/// typeset by TeX, a graph laid out by Graphviz). PNG always; GIF (its
/// first frame), JPEG, WebP and BMP with the `image-formats` feature.
///
/// An error says why there is no picture: the file can't be read, is too
/// large, or is not an image of a format read here.
pub fn load_image(
    path: &std::path::Path,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    use std::io::Read;
    let fail = |why: String| format!("{}: {why}", path.display());
    // A regular file only: a FIFO would block the read forever, and a device
    // or a /proc file reports no length and never ends. The size is checked by
    // reading at most one byte past the limit, not by trusting the metadata,
    // so a file that grows after the check is still refused.
    let meta = std::fs::metadata(path).map_err(|e| fail(e.to_string()))?;
    if !meta.is_file() {
        return Err(fail("not a regular file".into()));
    }
    let mut bytes = Vec::new();
    std::fs::File::open(path)
        .and_then(|f| f.take(MAX_IMAGE_BYTES + 1).read_to_end(&mut bytes))
        .map_err(|e| fail(e.to_string()))?;
    if bytes.len() as u64 > MAX_IMAGE_BYTES {
        return Err(fail(format!("larger than {MAX_IMAGE_BYTES} bytes")));
    }
    // Decoded only a few at a time: each may take seconds and the decoded
    // image's size in memory, and a document's images are asked for all at
    // once. Taken after the read, so a read that never ends (a hung network
    // mount) holds up only its own request.
    let _slot = DecodeSlot::take();
    image_picture(bytes, cols, rows, cell).map_err(fail)
}

/// How many [`load_image`] calls decode at once. A document can
/// show dozens of images, each of a small file that may decode to 64 MiB
/// (16 M pixels) in a second or two.
const MAX_DECODES: usize = 2;

/// One of [`MAX_DECODES`] places to decode in, held while it lives.
struct DecodeSlot;

static DECODES_BUSY: std::sync::Mutex<usize> = std::sync::Mutex::new(0);
static DECODE_FREED: std::sync::Condvar = std::sync::Condvar::new();

impl DecodeSlot {
    /// A place, once one is free.
    fn take() -> DecodeSlot {
        let mut busy = DECODES_BUSY.lock().unwrap_or_else(|e| e.into_inner());
        while *busy >= MAX_DECODES {
            busy = DECODE_FREED.wait(busy).unwrap_or_else(|e| e.into_inner());
        }
        *busy += 1;
        DecodeSlot
    }
}

impl Drop for DecodeSlot {
    fn drop(&mut self) {
        *DECODES_BUSY.lock().unwrap_or_else(|e| e.into_inner()) -= 1;
        DECODE_FREED.notify_one();
    }
}

/// The room an image's pixels are kept in, shown in `grid` cells of `cell`
/// pixels: the cells' pixels, what is drawn. A larger image is kept shrunk
/// to it, not whole (a 12-megapixel photo is 48 MB of RGBA), as a page of
/// pictures is kept while it is shown. After the font grows, a picture is
/// drawn larger than its pixels until it is read again.
fn room(grid: (u16, u16), cell: (u16, u16)) -> (u32, u32) {
    let side = |cells: u16, px: u16| u32::from(cells) * u32::from(px.max(1));
    (side(grid.0, cell.0), side(grid.1, cell.1))
}

/// `image` placed, shrunk to its [`room`] first if it is larger.
fn placed_shrunk(image: Rgba, cols: u16, rows: u16, cell: (u16, u16)) -> CapturedImage {
    // Laid out by its own size: shrunk, it fills the same cells the same way.
    let (grid, fit) = layout(image.width, image.height, cols, rows, cell);
    let (max_w, max_h) = room(grid, cell);
    let image = super::graphics::render::shrink(&image, max_w, max_h).unwrap_or(image);
    let data = ImageData::new(32, image.width, image.height, image.pixels);
    placed_as(data, grid, fit, cell)
}

/// [`load_image`] of the file's bytes.
fn image_picture(
    bytes: Vec<u8>,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    const PNG_SIGNATURE: &[u8] = b"\x89PNG\r\n\x1a\n";
    if bytes.starts_with(PNG_SIGNATURE) {
        return png_picture(bytes, cols, rows, cell);
    }
    #[cfg(feature = "image-formats")]
    {
        let image = crate::services::image_decode::decode_rgba(
            &bytes,
            super::graphics::render::MAX_DECODED_PIXELS,
        )?;
        Ok(placed_shrunk(image, cols, rows, cell))
    }
    #[cfg(not(feature = "image-formats"))]
    {
        let _ = (cols, rows, cell);
        Err("not a PNG (this build reads no other image format)".into())
    }
}

/// A PNG's bytes as a picture, as [`image_picture`]. One that fits its
/// [`room`] is kept as it is: a kitty terminal is sent the PNG itself. A
/// larger one is decoded here, off the thread that draws, and kept shrunk:
/// kept whole, its first drawing decoded all of it and held the pixels while
/// it lived (64 MiB for a 4096x4096 PNG of a few kilobytes).
fn png_picture(
    bytes: Vec<u8>,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    let (width, height) = {
        let reader = png::Decoder::new(std::io::Cursor::new(&bytes))
            .read_info()
            .map_err(|e| format!("not a PNG: {e}"))?;
        let info = reader.info();
        (info.width, info.height)
    };
    check_size(width, height)?;
    let png = ImageData::new(100, width, height, bytes);
    let (grid, fit) = layout(width, height, cols, rows, cell);
    let (max_w, max_h) = room(grid, cell);
    if width <= max_w && height <= max_h {
        return Ok(placed_as(png, grid, fit, cell));
    }
    let image = super::graphics::render::decode(&png)
        .ok_or_else(|| "a PNG that could not be decoded".to_string())?;
    Ok(placed_shrunk(image, cols, rows, cell))
}

/// An image too empty or too large to draw.
fn check_size(width: u32, height: u32) -> Result<(), String> {
    if width == 0 || height == 0 {
        return Err("an empty image".into());
    }
    // Over the decode limit a sixel or half-block terminal could draw nothing
    // in the rows the picture holds, and the workspace server refuses it.
    if u64::from(width) * u64::from(height) > super::graphics::render::MAX_DECODED_PIXELS {
        return Err(format!("{width}x{height} is too large to draw"));
    }
    Ok(())
}

/// The cells a `width` × `height` pixel image takes, given at most `cols` ×
/// `rows` cells of `cell` pixels, and how it is fitted to them: at its own
/// size if that fits, else as large as fits, keeping its aspect.
fn layout(width: u32, height: u32, cols: u16, rows: u16, cell: (u16, u16)) -> ((u16, u16), Fit) {
    let (cols, rows) = (u32::from(cols.max(1)), u32::from(rows.max(1)));
    let (cw, ch) = (u32::from(cell.0.max(1)), u32::from(cell.1.max(1)));
    let natural = (width.div_ceil(cw), height.div_ceil(ch));
    let (grid, fit) = if natural.0 <= cols && natural.1 <= rows {
        (natural, Fit::Natural)
    } else if u64::from(width) * u64::from(rows * ch) >= u64::from(height) * u64::from(cols * cw) {
        // The width binds: as wide as the room, the height following.
        let h = (u64::from(height) * u64::from(cols * cw)).div_ceil(u64::from(width));
        (
            (cols, (h.div_ceil(u64::from(ch)) as u32).clamp(1, rows)),
            Fit::Width,
        )
    } else {
        let w = (u64::from(width) * u64::from(rows * ch)).div_ceil(u64::from(height));
        (
            ((w.div_ceil(u64::from(cw)) as u32).clamp(1, cols), rows),
            Fit::Height,
        )
    };
    ((grid.0 as u16, grid.1 as u16), fit)
}

/// `data` shown in `grid` cells, fitted to them by `fit`.
fn placed_as(data: ImageData, grid: (u16, u16), fit: Fit, cell: (u16, u16)) -> CapturedImage {
    let (width, height) = (data.width, data.height);
    let draw = ImageDraw {
        image: std::sync::Arc::new(data),
        placement: 1,
        grid,
        src: [0, 0, width, height],
        part: [0, 0, grid.0, grid.1],
        at: (0, 0),
        z: 0,
        offset: (0, 0),
        fit,
        placeholder: false,
        laid_out_cell: cell,
    };
    CapturedImage {
        draws: vec![draw],
        cols: grid.0,
        rows: grid.1,
        by_program: false,
    }
}

#[cfg(test)]
mod png_tests {
    use super::*;

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut enc = png::Encoder::new(&mut out, width, height);
        enc.set_color(png::ColorType::Rgba);
        enc.set_depth(png::BitDepth::Eight);
        let mut w = enc.write_header().unwrap();
        w.write_image_data(&vec![255; (width * height * 4) as usize])
            .unwrap();
        drop(w);
        out
    }

    #[test]
    fn a_png_that_fits_is_shown_at_its_own_size() {
        let p = png_picture(png(25, 30), 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (3, 2));
        let d = &p.draws[0];
        assert_eq!(d.fit, Fit::Natural);
        assert_eq!(d.image.format, 100);
        assert_eq!((d.image.width, d.image.height), (25, 30));
        assert_eq!(d.part, [0, 0, 3, 2]);
    }

    #[test]
    fn a_wide_png_is_scaled_to_the_width_it_has() {
        // 400x40 px in 10 columns of 10x20: 100 px wide, so 10 px tall.
        let p = png_picture(png(400, 40), 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (10, 1));
        assert_eq!(p.draws[0].fit, Fit::Width);
        // Larger than its cells (100x20 px): decoded, and kept so.
        let d = &p.draws[0];
        assert_eq!(
            (d.image.format, d.image.width, d.image.height),
            (32, 100, 10)
        );
        assert_eq!(d.src, [0, 0, 100, 10]);
    }

    #[test]
    fn a_tall_png_is_scaled_to_the_rows_it_has() {
        // 40x400 px in 5 rows of 10x20: 100 px tall, so 10 px wide.
        let p = png_picture(png(40, 400), 10, 5, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (1, 5));
        assert_eq!(p.draws[0].fit, Fit::Height);
    }

    /// GIF, JPEG, WebP and BMP files are decoded in-process, to RGBA, and
    /// placed as a PNG is: here 25x30 px in cells of 10x20 is 3x2 cells.
    #[cfg(feature = "image-formats")]
    #[test]
    fn other_image_formats_are_decoded_to_rgba() {
        use crate::services::image_decode::fixtures;
        for &(format, kind) in fixtures::ALL {
            let bytes = fixtures::solid(kind, 25, 30, [200, 40, 10]);
            let p = image_picture(bytes, 10, 10, (10, 20))
                .unwrap_or_else(|e| panic!("{format:?}: {e}"));
            assert_eq!((p.cols, p.rows), (3, 2), "{format:?}");
            let data = &p.draws[0].image;
            assert_eq!((data.format, data.width, data.height), (32, 25, 30));
            assert_eq!(data.bytes.len(), 25 * 30 * 4);
            // The color survives (JPEG within its loss).
            assert!(data.bytes[0] > 150 && data.bytes[1] < 90, "{format:?}");
        }
    }

    /// A decoded image is kept no larger than the cells it takes: 400x300
    /// px in 10 columns of 10x20 px takes 10x4 cells, so 100x75.
    #[cfg(feature = "image-formats")]
    #[test]
    fn a_large_decoded_image_is_kept_at_its_cells_size() {
        use crate::services::image_decode::fixtures;
        let (_, bmp) = fixtures::ALL
            .iter()
            .find(|(name, _)| *name == "bmp")
            .unwrap();
        let bytes = fixtures::solid(*bmp, 400, 300, [1, 2, 3]);
        let p = image_picture(bytes, 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (10, 4));
        let d = &p.draws[0];
        assert_eq!((d.image.width, d.image.height), (100, 75));
        assert_eq!(d.src, [0, 0, 100, 75]);
        assert_eq!(d.grid, (10, 4));
        assert_eq!(d.fit, Fit::Width);
    }

    /// A PNG whose header claims 2^31 - 1 pixels a side (the most PNG
    /// allows) is refused from its header: nothing is decoded or kept.
    #[test]
    fn a_png_claiming_an_absurd_size_is_refused_from_its_header() {
        let mut bytes = png(16, 16);
        let i = bytes.windows(4).position(|w| w == b"IHDR").unwrap();
        bytes[i + 4..i + 12].copy_from_slice(&[0x7f, 0xff, 0xff, 0xff, 0x7f, 0xff, 0xff, 0xff]);
        // The chunk's CRC (over its type and data), or the header is
        // rejected as corrupt rather than as too large.
        let crc = !bytes[i..i + 17].iter().fold(!0u32, |mut crc, &byte| {
            crc ^= u32::from(byte);
            for _ in 0..8 {
                crc = (crc >> 1) ^ (0xedb8_8320 & 0u32.wrapping_sub(crc & 1));
            }
            crc
        });
        bytes[i + 17..i + 21].copy_from_slice(&crc.to_be_bytes());
        // The png crate's own limits refuse it as it reads the header.
        let why = image_picture(bytes, 10, 10, (10, 20)).err().unwrap();
        assert!(why.contains("limits") || why.contains("too large"), "{why}");
    }

    /// However many ask at once, at most `MAX_DECODES` decode together.
    #[test]
    fn only_a_few_decode_at_once() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        static NOW: AtomicUsize = AtomicUsize::new(0);
        static MOST: AtomicUsize = AtomicUsize::new(0);
        let threads: Vec<_> = (0..8)
            .map(|_| {
                std::thread::spawn(|| {
                    let _slot = DecodeSlot::take();
                    let n = NOW.fetch_add(1, Ordering::SeqCst) + 1;
                    MOST.fetch_max(n, Ordering::SeqCst);
                    std::thread::sleep(std::time::Duration::from_millis(20));
                    NOW.fetch_sub(1, Ordering::SeqCst);
                })
            })
            .collect();
        for t in threads {
            t.join().unwrap();
        }
        let most = MOST.load(Ordering::SeqCst);
        assert!((1..=MAX_DECODES).contains(&most), "{most} at once");
    }

    #[test]
    fn a_png_is_kept_as_it_is() {
        let p = image_picture(png(25, 30), 10, 10, (10, 20)).unwrap();
        assert_eq!(p.draws[0].image.format, 100);
    }

    #[test]
    fn what_is_no_image_says_so() {
        let why =
            image_picture(b"plain text, not a picture".to_vec(), 10, 10, (10, 20)).unwrap_err();
        assert!(why.contains("not a"), "{why}");
    }

    #[test]
    fn what_is_not_a_png_says_so() {
        assert!(png_picture(b"GIF89a".to_vec(), 10, 10, (10, 20))
            .unwrap_err()
            .contains("not a PNG"));
        let missing = std::path::Path::new("/nonexistent/fresh-test.png");
        assert!(load_image(missing, 10, 10, (10, 20)).is_err());
    }

    #[test]
    fn a_png_file_is_read_and_anything_but_a_regular_file_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("p.png");
        std::fs::write(&file, png(25, 30)).unwrap();
        let p = load_image(&file, 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (3, 2));
        assert!(!p.by_program);

        let why = load_image(dir.path(), 10, 10, (10, 20)).unwrap_err();
        assert!(why.contains("not a regular file"), "{why}");
        #[cfg(unix)]
        {
            // A device reports no length and never ends.
            let why = load_image(std::path::Path::new("/dev/zero"), 10, 10, (10, 20)).unwrap_err();
            assert!(why.contains("not a regular file"), "{why}");
        }
    }
}
