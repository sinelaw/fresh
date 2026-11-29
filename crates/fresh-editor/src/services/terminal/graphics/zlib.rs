//! zlib, the compression kitty's graphics protocol names `o=z`: inflating
//! what programs send, deflating what goes to an outer kitty.
//!
//! Through `flate2`, which every Debian suite packages at a version Fresh
//! accepts. Its backend is whichever the build enables: zlib-rs in Fresh's
//! own builds (another dependency turns it on), miniz_oxide otherwise; both
//! produce standard zlib, at slightly different sizes.

use std::io::Write;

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

/// `data` inflated, if it is a complete zlib stream that inflates to at most
/// `limit` bytes; never more than `limit + 1` bytes are produced finding out.
///
/// Inflated step by step rather than through a reader: a reader takes the end
/// of the input for the end of the data, so a truncated stream would come out
/// as its first part (zlib-rs does that). Only a stream that reaches its end
/// marker is accepted: an inflater that stops making progress before it has
/// means the input ran out early.
pub(super) fn decompress(data: &[u8], limit: usize) -> Option<Vec<u8>> {
    let mut inflater = flate2::Decompress::new(true);
    let mut out: Vec<u8> = Vec::new();
    loop {
        // Room to inflate into, never past one byte over the limit.
        if out.len() == out.capacity() {
            if out.len() > limit {
                return None;
            }
            let room = (limit + 1 - out.len()).min(out.len().max(64 * 1024));
            out.reserve_exact(room);
        }
        let (read, made) = (inflater.total_in(), out.len());
        let input = data.get(usize::try_from(read).ok()?..)?;
        let status = inflater
            .decompress_vec(input, &mut out, flate2::FlushDecompress::None)
            .ok()?;
        if out.len() > limit {
            return None;
        }
        if status == flate2::Status::StreamEnd {
            return Some(out);
        }
        // Room to write into and nothing read or written: the input ended
        // before the stream did.
        if inflater.total_in() == read && out.len() == made {
            return None;
        }
    }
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
        for cut in 0..z.len() {
            assert_eq!(decompress(&z[..cut], 10_000), None, "truncated at {cut}");
        }
        // Output that needs the buffer grown several times.
        let big: Vec<u8> = (0..3_000_000u32)
            .map(|i| (i.wrapping_mul(2_654_435_761) >> 13) as u8)
            .collect();
        let zb = compress(&big);
        assert_eq!(decompress(&zb, big.len()).as_deref(), Some(&big[..]));
        assert_eq!(decompress(&zb, big.len() - 1), None);
        assert_eq!(decompress(&compress(&[]), 0).as_deref(), Some(&[][..]));
    }
}
