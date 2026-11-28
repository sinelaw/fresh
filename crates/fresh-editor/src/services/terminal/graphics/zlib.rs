//! zlib, the compression kitty's graphics protocol names `o=z`: inflating
//! what programs send, deflating what goes to an outer kitty.
//!
//! Through `flate2`, which every Debian suite packages at a version Fresh
//! accepts (its backend is the same pure-Rust miniz_oxide).

use std::io::{Read, Write};

/// `data` deflated at the fastest level: on the pages a document viewer
/// sends (8 MB of RGBA), 14-16x smaller in about 10 ms, where higher levels
/// take 3-6x longer for 20-30% less.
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
        assert!(z.len() < 100);
        assert_eq!(decompress(&z, 10_000).as_deref(), Some(&data[..]));
        assert_eq!(decompress(&z, 9_999), None, "past the limit");
        assert_eq!(decompress(b"not zlib", 100), None);
        assert_eq!(decompress(&z[..z.len() / 2], 10_000), None, "truncated");
    }
}
