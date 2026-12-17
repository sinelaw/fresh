//! The images a typeset page shows: a `data:` URL's or a file's bytes, their
//! size, and their pixels.

use crate::services::terminal::graphics::image::{ImageData, Rgba};
use base64::Engine as _;
use fresh_core::typeset::TypesetImageSize;

/// Largest image file read, in bytes.
const MAX_BYTES: u64 = 64 << 20;

/// An image's bytes: a `data:` URL's (base64 or not), or a file's.
pub fn bytes(src: &str) -> Option<Vec<u8>> {
    if let Some(rest) = src.strip_prefix("data:") {
        let (head, body) = rest.split_once(',')?;
        return if head.ends_with(";base64") {
            base64::engine::general_purpose::STANDARD
                .decode(body.trim().as_bytes())
                .ok()
        } else {
            Some(body.as_bytes().to_vec())
        };
    }
    let path = src.strip_prefix("file://").unwrap_or(src);
    let meta = std::fs::metadata(path).ok()?;
    (meta.len() <= MAX_BYTES).then(|| std::fs::read(path).ok())?
}

/// Whether `bytes` is a JPEG.
pub fn is_jpeg(bytes: &[u8]) -> bool {
    bytes.starts_with(&[0xFF, 0xD8, 0xFF])
}

/// Whether `bytes` is a PNG.
fn is_png(bytes: &[u8]) -> bool {
    bytes.starts_with(b"\x89PNG\r\n\x1a\n")
}

/// The size of the image `src` names, without decoding it where the header
/// tells it.
pub fn size(src: &str) -> Option<TypesetImageSize> {
    let bytes = bytes(src)?;
    if is_png(&bytes) {
        let reader = png::Decoder::new(std::io::Cursor::new(&bytes))
            .read_info()
            .ok()?;
        let info = reader.info();
        return Some(TypesetImageSize {
            width: info.width,
            height: info.height,
        });
    }
    if is_jpeg(&bytes) {
        if let Some((width, height, _)) = jpeg_header(&bytes) {
            return Some(TypesetImageSize { width, height });
        }
    }
    let rgba = decode(&bytes)?;
    Some(TypesetImageSize {
        width: rgba.width,
        height: rgba.height,
    })
}

/// `bytes` decoded to pixels: a PNG always; GIF, JPEG, WebP and BMP with
/// the `image-formats` feature.
pub fn decode(bytes: &[u8]) -> Option<Rgba> {
    use crate::services::terminal::graphics::render::MAX_DECODED_PIXELS;
    if is_png(bytes) {
        let (width, height) = {
            let reader = png::Decoder::new(std::io::Cursor::new(bytes))
                .read_info()
                .ok()?;
            (reader.info().width, reader.info().height)
        };
        return crate::services::terminal::graphics::render::decode(&ImageData::new(
            100,
            width,
            height,
            bytes.to_vec(),
        ));
    }
    #[cfg(feature = "image-formats")]
    {
        crate::services::image_decode::decode_rgba(bytes, MAX_DECODED_PIXELS).ok()
    }
    #[cfg(not(feature = "image-formats"))]
    {
        let _ = MAX_DECODED_PIXELS;
        None
    }
}

/// A JPEG's width, height and number of color components, from its frame
/// header.
pub fn jpeg_header(bytes: &[u8]) -> Option<(u32, u32, u8)> {
    let mut i = 2;
    while i + 4 <= bytes.len() {
        if bytes[i] != 0xFF {
            return None;
        }
        let marker = bytes[i + 1];
        if marker == 0xFF {
            i += 1;
            continue;
        }
        let len = usize::from(u16::from_be_bytes([bytes[i + 2], bytes[i + 3]]));
        // Start of frame: baseline, extended, progressive (not lossless or
        // arithmetic, which a PDF reader may not read).
        if matches!(marker, 0xC0..=0xC2) {
            let f = bytes.get(i + 4..i + 4 + 6)?;
            let height = u32::from(u16::from_be_bytes([f[1], f[2]]));
            let width = u32::from(u16::from_be_bytes([f[3], f[4]]));
            return Some((width, height, f[5]));
        }
        if matches!(marker, 0xC3 | 0xC5..=0xCF) && marker != 0xC8 && marker != 0xCC {
            return None;
        }
        i += 2 + len;
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn png(w: u32, h: u32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut enc = png::Encoder::new(&mut out, w, h);
        enc.set_color(png::ColorType::Rgba);
        enc.set_depth(png::BitDepth::Eight);
        let mut writer = enc.write_header().unwrap();
        writer
            .write_image_data(&vec![200; (w * h * 4) as usize])
            .unwrap();
        drop(writer);
        out
    }

    #[test]
    fn a_data_url_png_has_its_size() {
        let url = format!(
            "data:image/png;base64,{}",
            base64::engine::general_purpose::STANDARD.encode(png(7, 3))
        );
        let s = size(&url).unwrap();
        assert_eq!((s.width, s.height), (7, 3));
        assert_eq!(
            decode(&bytes(&url).unwrap()).unwrap().pixels.len(),
            7 * 3 * 4
        );
        assert!(size("data:image/png;base64,!!").is_none());
        assert!(size("/no/such/file.png").is_none());
    }

    #[test]
    fn a_jpeg_header_tells_its_size() {
        // SOI, an APP0 of 2 bytes, then a baseline frame header 16 x 9, 3
        // components.
        let jpeg = [
            0xFF, 0xD8, 0xFF, 0xE0, 0x00, 0x02, 0xFF, 0xC0, 0x00, 0x11, 0x08, 0x00, 0x09, 0x00,
            0x10, 0x03,
        ];
        assert!(is_jpeg(&jpeg));
        assert_eq!(jpeg_header(&jpeg), Some((16, 9, 3)));
    }
}
