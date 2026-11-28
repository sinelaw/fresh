//! zlib, the compression kitty's graphics protocol names `o=z`: inflating
//! what programs send, deflating what goes to an outer kitty.
//!
//! Through `flate2`, which every Debian suite packages at a version Fresh
//! accepts. Its backend is whichever the build enables: zlib-rs in Fresh's
//! own builds (another dependency turns it on), miniz_oxide otherwise; both
//! produce standard zlib, at slightly different sizes.

use std::io::{Read, Write};

/// `data` deflated at the fastest level. On the pages a document viewer
/// sends (8 MB of RGBA), measured with zlib-rs: 12.5-14x smaller in 6-10 ms,
/// where level 6 takes 2-3.5x longer for a third less.
pub(super) fn compress(data: &[u8]) -> Vec<u8> {
    let mut encoder = flate2::write::ZlibEncoder::new(
        Vec::with_capacity(data.len() / 8),
        flate2::Compression::fast(),
    );
    // Writing to a Vec cannot fail.
    encoder.write_all(data).expect("deflating into memory");
    encoder.finish().expect("deflating into memory")
}

/// `data` inflated, if it is valid zlib and inflates to at most `limit`
/// bytes; never more than `limit + 1` bytes are produced finding out.
pub(super) fn decompress(data: &[u8], limit: usize) -> Option<Vec<u8>> {
    let mut out = Vec::new();
    flate2::read::ZlibDecoder::new(data)
        .take(limit as u64 + 1)
        .read_to_end(&mut out)
        .ok()?;
    (out.len() <= limit).then_some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn round_trip_and_limit() {
        let data = vec![7u8; 10_000];
        let z = compress(&data);
        // The exact size depends on the backend (69 bytes with miniz_oxide,
        // 107 with zlib-rs): only "much smaller" is the point.
        assert!(z.len() * 10 < data.len(), "{} bytes", z.len());
        assert_eq!(decompress(&z, 10_000).as_deref(), Some(&data[..]));
        assert_eq!(decompress(&z, 9_999), None, "past the limit");
        assert_eq!(decompress(b"not zlib", 100), None);
        assert_eq!(decompress(&z[..z.len() / 2], 10_000), None, "truncated");
    }
}
