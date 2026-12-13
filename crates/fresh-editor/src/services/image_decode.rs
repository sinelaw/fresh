//! Decoding GIF, JPEG, WebP and BMP images to RGBA pixels: the one place
//! Fresh uses the `image` crate (the `image-formats` feature). Nothing else
//! names it; callers get an [`Rgba`] and a `String` error.
//!
//! The bytes are untrusted (any image a Markdown document links, any image
//! file opened: a plugin's `loadImageFile`), so the decoders are boxed in,
//! and the crate's dependencies kept to what these four decoders need
//! (`Cargo.toml`):
//!
//! * **Formats are an allowlist** ([`ALLOWED`]), told from the bytes, never
//!   from a file name. The crate is built with only these four decoders
//!   (`Cargo.toml`), and the list is checked here as well, so a decoder
//!   another crate's features switch on is still never reached. PNG is not
//!   on it: PNG goes through the `png` crate, kept as it is for kitty.
//! * **Size is checked before anything is decoded**, from the header: no
//!   side over [`MAX_SIDE`], no more than the caller's pixel budget, and the
//!   decoder's own buffer no larger than that budget's RGBA. The decoder is
//!   given the same limits, for what it allocates itself.
//! * **Only the first frame** of an animated GIF is read.
//! * **A panic in a decoder is an error** ([`super::contained_panic`]), not
//!   the end of the editor.
//!
//! What this does not bound is time: a decoder runs to the end on the
//! thread that called it, and nothing can stop it there. The size limits
//! bound the work, as every decoder here does work in proportion to the
//! pixels it writes.
//!
//! EXIF orientation (JPEG, WebP) is applied, so a phone's photo stands as it
//! was taken.

use super::terminal::graphics::image::Rgba;
use image::{DynamicImage, ImageDecoder, ImageFormat, ImageReader, Limits};
use std::io::Cursor;

/// The formats decoded, as the bytes tell them.
const ALLOWED: &[ImageFormat] = &[
    ImageFormat::Gif,
    ImageFormat::Jpeg,
    ImageFormat::WebP,
    ImageFormat::Bmp,
];

/// The formats decoded, for messages.
const FORMATS: &str = "GIF, JPEG, WebP, BMP";

/// The longest side, in pixels, of an image decoded.
const MAX_SIDE: u32 = 16 << 10;

/// `bytes` decoded, if it is an image of one of [`FORMATS`] of at most
/// `max_pixels` pixels and [`MAX_SIDE`] a side.
pub fn decode_rgba(bytes: &[u8], max_pixels: u64) -> Result<Rgba, String> {
    let mut reader = ImageReader::new(Cursor::new(bytes))
        .with_guessed_format()
        .map_err(|e| e.to_string())?;
    if !reader.format().is_some_and(|f| ALLOWED.contains(&f)) {
        return Err(format!(
            "not an image of a format Fresh reads (PNG, {FORMATS})"
        ));
    }
    let max_bytes = max_pixels.saturating_mul(4);
    let mut limits = Limits::default();
    limits.max_image_width = Some(MAX_SIDE);
    limits.max_image_height = Some(MAX_SIDE);
    limits.max_alloc = Some(max_bytes);
    reader.limits(limits);

    super::contained_panic::contain(move || {
        let mut decoder = reader.into_decoder().map_err(|e| e.to_string())?;
        let (width, height) = decoder.dimensions();
        if width == 0 || height == 0 {
            return Err("an empty image".to_string());
        }
        // The decoder's own buffer too: `decode()` checks it, and
        // `into_decoder()` does not.
        if width > MAX_SIDE
            || height > MAX_SIDE
            || u64::from(width) * u64::from(height) > max_pixels
            || decoder.total_bytes() > max_bytes
        {
            return Err(format!("{width}x{height} is too large to draw"));
        }
        // An EXIF block that cannot be read leaves the image as it is
        // stored: it is still a picture.
        let orientation = decoder
            .orientation()
            .unwrap_or(image::metadata::Orientation::NoTransforms);
        let mut image = DynamicImage::from_decoder(decoder).map_err(|e| e.to_string())?;
        image.apply_orientation(orientation);
        let rgba = image.into_rgba8();
        Ok(Rgba {
            width: rgba.width(),
            height: rgba.height(),
            pixels: rgba.into_raw(),
        })
    })
    .map_err(|panic| format!("the image decoder failed: {panic}"))?
}

/// Test images, encoded with the same crate.
#[cfg(test)]
pub(crate) mod fixtures {
    use image::{ImageEncoder, ImageFormat, Rgb, RgbImage};

    /// The formats [`super::decode_rgba`] reads, each with a name.
    pub(crate) const ALL: &[(&str, ImageFormat)] = &[
        ("gif", ImageFormat::Gif),
        ("jpeg", ImageFormat::Jpeg),
        ("webp", ImageFormat::WebP),
        ("bmp", ImageFormat::Bmp),
    ];

    /// A `width` × `height` image of one colour, in `format`.
    pub(crate) fn solid(format: ImageFormat, width: u32, height: u32, rgb: [u8; 3]) -> Vec<u8> {
        let mut bytes = std::io::Cursor::new(Vec::new());
        image::DynamicImage::ImageRgb8(RgbImage::from_pixel(width, height, Rgb(rgb)))
            .write_to(&mut bytes, format)
            .unwrap();
        bytes.into_inner()
    }

    /// A JPEG `width` × `height` as stored, with an EXIF block saying it is
    /// to be turned a quarter clockwise (orientation 6).
    pub(crate) fn jpeg_turned_right(width: u32, height: u32) -> Vec<u8> {
        // A little-endian TIFF header, then one IFD of one entry:
        // tag 0x0112 (orientation), type 3 (SHORT), count 1, value 6.
        let mut exif = b"II*\0".to_vec();
        exif.extend_from_slice(&8u32.to_le_bytes());
        exif.extend_from_slice(&1u16.to_le_bytes());
        for v in [0x0112u16, 3] {
            exif.extend_from_slice(&v.to_le_bytes());
        }
        exif.extend_from_slice(&1u32.to_le_bytes());
        exif.extend_from_slice(&6u16.to_le_bytes());
        exif.extend_from_slice(&[0, 0, 0, 0, 0, 0]);
        let mut bytes = Vec::new();
        let mut encoder = image::codecs::jpeg::JpegEncoder::new(&mut bytes);
        encoder.set_exif_metadata(exif).unwrap();
        let pixels = vec![128; (width * height * 3) as usize];
        encoder
            .write_image(&pixels, width, height, image::ExtendedColorType::Rgb8)
            .unwrap();
        bytes
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const BUDGET: u64 = 1 << 20;

    #[test]
    fn each_format_is_decoded_to_rgba() {
        for &(name, format) in fixtures::ALL {
            let bytes = fixtures::solid(format, 25, 30, [200, 40, 10]);
            let image = decode_rgba(&bytes, BUDGET).unwrap_or_else(|e| panic!("{name}: {e}"));
            assert_eq!((image.width, image.height), (25, 30), "{name}");
            assert_eq!(image.pixels.len(), 25 * 30 * 4, "{name}");
            // The colour survives (JPEG within its loss), opaque.
            let p = &image.pixels[..4];
            assert!(p[0] > 150 && p[1] < 90 && p[3] == 255, "{name}: {p:?}");
        }
    }

    #[test]
    fn a_format_off_the_list_is_refused_by_its_bytes() {
        // A PNG is an image `image` knows (by its signature), but not one
        // decoded here.
        let why = decode_rgba(b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR", BUDGET)
            .err()
            .unwrap();
        assert!(why.contains("not an image of a format"), "{why}");
        // TIFF, whatever the file is called.
        let why = decode_rgba(b"II*\0\x08\0\0\0\0\0", BUDGET).err().unwrap();
        assert!(why.contains("not an image of a format"), "{why}");
        let why = decode_rgba(b"hello", BUDGET).err().unwrap();
        assert!(why.contains("not an image of a format"), "{why}");
    }

    #[test]
    fn an_image_over_the_budget_is_refused_before_it_is_decoded() {
        for &(name, format) in fixtures::ALL {
            let bytes = fixtures::solid(format, 40, 30, [0, 0, 0]);
            let why = decode_rgba(&bytes, 40 * 30 - 1).err().unwrap();
            assert!(why.contains("40x30 is too large"), "{name}: {why}");
            assert!(decode_rgba(&bytes, 40 * 30).is_ok(), "{name}");
        }
    }

    #[test]
    fn a_side_over_the_limit_is_refused() {
        // A BMP header claiming 20000 x 1 pixels, and no pixels.
        let mut bmp = b"BM".to_vec();
        bmp.extend_from_slice(&[0; 8]);
        bmp.extend_from_slice(&54u32.to_le_bytes());
        bmp.extend_from_slice(&40u32.to_le_bytes());
        bmp.extend_from_slice(&20000i32.to_le_bytes());
        bmp.extend_from_slice(&1i32.to_le_bytes());
        bmp.extend_from_slice(&1u16.to_le_bytes());
        bmp.extend_from_slice(&24u16.to_le_bytes());
        bmp.extend_from_slice(&[0; 24]);
        let why = decode_rgba(&bmp, u64::MAX).err().unwrap();
        assert!(
            why.contains("20000x1 is too large") || why.contains("limit"),
            "{why}"
        );
    }

    /// A small file whose header claims an absurd size is refused at once,
    /// with nothing decoded or allocated for it: each format's size fields
    /// set as large as they go.
    #[test]
    fn a_header_claiming_an_absurd_size_is_refused_at_once() {
        let patched = |name: &str, patch: &dyn Fn(&mut Vec<u8>)| {
            let (_, format) = fixtures::ALL.iter().find(|(n, _)| *n == name).unwrap();
            let mut bytes = fixtures::solid(*format, 16, 16, [9, 9, 9]);
            patch(&mut bytes);
            bytes
        };
        let find = |b: &[u8], what: &[u8]| b.windows(what.len()).position(|w| w == what).unwrap();
        let cases: Vec<(&str, Vec<u8>)> = vec![
            // JPEG: the frame header's height and width, 65535 each.
            (
                "jpeg",
                patched("jpeg", &|b| {
                    let i = find(b, &[0xff, 0xc0]);
                    b[i + 5..i + 9].copy_from_slice(&[0xff; 4]);
                }),
            ),
            // GIF: the logical screen, and the frame, 65535 x 65535.
            (
                "gif",
                patched("gif", &|b| {
                    b[6..10].copy_from_slice(&[0xff; 4]);
                    let i = find(b, &[0x2c, 0, 0, 0, 0]);
                    b[i + 5..i + 9].copy_from_slice(&[0xff; 4]);
                }),
            ),
            // WebP (lossless): 14-bit sides, 16384 x 16384.
            (
                "webp",
                patched("webp", &|b| {
                    let i = find(b, b"VP8L") + 9;
                    let rest =
                        u32::from_le_bytes(b[i..i + 4].try_into().unwrap()) & !((1 << 28) - 1);
                    b[i..i + 4].copy_from_slice(&(rest | 0x0fff_ffff).to_le_bytes());
                }),
            ),
            // BMP: 2^31 - 1 wide, and as tall.
            (
                "bmp",
                patched("bmp", &|b| {
                    b[18..26].copy_from_slice(&[0xff, 0xff, 0xff, 0x7f, 0xff, 0xff, 0xff, 0x7f]);
                }),
            ),
        ];
        for (name, bytes) in cases {
            let started = std::time::Instant::now();
            let why = decode_rgba(&bytes, BUDGET)
                .err()
                .unwrap_or_else(|| panic!("{name} decoded"));
            assert!(
                started.elapsed() < std::time::Duration::from_millis(200),
                "{name}: {why}"
            );
        }
    }

    #[test]
    fn a_truncated_image_is_an_error() {
        for &(name, format) in fixtures::ALL {
            let bytes = fixtures::solid(format, 40, 30, [9, 9, 9]);
            let cut = &bytes[..bytes.len() / 2];
            assert!(decode_rgba(cut, BUDGET).is_err(), "{name}");
        }
    }

    #[test]
    fn exif_orientation_is_applied() {
        let image = decode_rgba(&fixtures::jpeg_turned_right(8, 2), BUDGET).unwrap();
        assert_eq!((image.width, image.height), (2, 8));
    }
}
