//! Display width calculation for Unicode text
//!
//! This module provides utilities for calculating the visual display width
//! of characters and strings on a terminal. This is essential for proper
//! cursor positioning, line wrapping, and UI layout with CJK characters,
//! emoji, and other double-width or zero-width characters.
//!
//! **The unit of a column is the grapheme cluster, not the `char`.** The
//! byte↔column helpers here walk [`clusters`] for that reason: a cluster can
//! be wider than its codepoints add up to (`U+FE0F` asks for emoji
//! presentation, drawn in two cells — see [`cluster_width`]), so a walk that
//! summed [`char_width`] put every column after such a sequence one cell left
//! of where the renderer, which measures clusters, draws it (issue #3956).

// `char_width` / `str_width` / `cluster_width` are the single source of truth
// in `fresh-core`, shared with the plugin runtime's `charWidth` /
// `stringWidth` APIs so plugins measure width exactly the way the editor lays
// out cells. The editor-specific byte/column helpers below build on them.
pub use fresh_core::display_width::{char_width, cluster_width, clusters, str_width};

/// Extension trait for convenient width calculation on string types.
pub trait DisplayWidth {
    /// Returns the display width (number of terminal columns) of this string.
    fn display_width(&self) -> usize;
}

impl DisplayWidth for str {
    #[inline]
    fn display_width(&self) -> usize {
        str_width(self)
    }
}

impl DisplayWidth for String {
    #[inline]
    fn display_width(&self) -> usize {
        str_width(self)
    }
}

/// Calculate the visual column (display width) at a given byte offset within a string.
///
/// Returns the summed width of every grapheme cluster that starts before the
/// given byte offset — the column the renderer draws that offset at, because
/// clusters are what it measures too.
///
/// An offset inside a character counts up to that character's start. Callers
/// are expected to pass boundaries — one that does not has an offset from
/// somewhere that does not respect characters, which is a bug worth finding
/// (issue #3285) — but a column is not worth crashing the editor over.
///
/// An offset *inside a cluster* — between a base and its marks or its
/// variation selector — counts the part of the cluster before it, measured as
/// the renderer would measure that part on its own. Nothing should produce
/// such an offset, but when something does this is the same answer
/// [`visual_column_of`] gives for it, which that function can only reach by
/// measuring a cut prefix; two helpers that disagreed about the same offset
/// would be the very thing this module exists to prevent.
#[inline]
pub fn visual_column_at_byte(s: &str, byte_offset: usize) -> usize {
    let end = byte_offset.min(s.len());
    debug_assert!(
        s.is_char_boundary(end),
        "byte offset {byte_offset} is inside a character"
    );
    let mut col = 0;
    for (at, cluster, width) in clusters(s) {
        if at >= end {
            break;
        }
        col += match at + cluster.len() <= end {
            true => width,
            // Cut inside this cluster: measure only the part before the
            // offset, as a run of its own.
            false => cluster_width(&cluster[..end - at]),
        };
    }
    col
}

/// Convert a visual column to a byte offset within a string.
///
/// Returns the byte offset of the grapheme cluster that starts at or after the
/// given visual column. If the visual column is beyond the string's width,
/// returns the string's length. The result is therefore always on a cluster
/// boundary — never between a base character and the marks or variation
/// selector that share its cell.
#[inline]
pub fn byte_offset_at_visual_column(s: &str, visual_col: usize) -> usize {
    let mut current_col = 0;
    for (byte_idx, _, width) in clusters(s) {
        if current_col >= visual_col {
            return byte_idx;
        }
        current_col += width;
    }
    s.len()
}

/// Convert a visual column to a byte offset, resolving to the grapheme
/// cluster whose cell **contains** the column (click semantics).
///
/// Differs from [`byte_offset_at_visual_column`] in two ways, both of
/// which matter when mapping a mouse click to a caret position:
///
/// * It advances one **grapheme cluster** at a time (measuring each with
///   [`cluster_width`], the same measure the renderer uses), so the returned
///   offset is always on a cluster boundary — a click never lands between
///   the codepoints of an emoji ZWJ sequence, a flag, or a Thai
///   combining cluster.
/// * It returns the cluster *containing* `visual_col` rather than the
///   first cluster starting at or after it, so clicking the right half of
///   a double-width glyph selects that glyph, not the next one.
///
/// Past the end of the string, returns the string's length.
#[inline]
pub fn grapheme_byte_at_visual_column(s: &str, visual_col: usize) -> usize {
    let mut col = 0usize;
    let mut end = 0usize;
    for (byte, cluster, w) in clusters(s) {
        if col + w > visual_col {
            return byte;
        }
        col += w;
        end = byte + cluster.len();
    }
    end
}

/// Visual column of a byte offset in its line, wide-char aware.
///
/// Returns `None` when the offset's line can't be resolved. The offset may
/// sit anywhere in the line, including on the line ending (which yields the
/// width of the full line content).
///
/// The line is cut at the offset *before* it is decoded. Cutting the decoded
/// string instead measured the offset against text of a different length
/// wherever the line holds invalid UTF-8 — each invalid byte decodes to a
/// three-byte U+FFFD — so a perfectly good offset could land inside a
/// character of the decoded text and panic (issue #3285).
///
/// Because the cut comes first, an offset inside a grapheme cluster is
/// measured against the part of that cluster before it, which is what
/// [`visual_column_at_byte`] answers for such an offset too.
pub fn visual_column_of(buffer: &crate::model::buffer::Buffer, offset: usize) -> Option<usize> {
    let line = buffer.get_line_number(offset);
    let line_start = buffer.line_start_offset(line)?;
    let content = buffer.get_line(line)?;
    let prefix = &content[..offset.saturating_sub(line_start).min(content.len())];
    let decoded = String::from_utf8_lossy(prefix);
    Some(visual_column_at_byte(&decoded, decoded.len()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_ascii_width() {
        assert_eq!(str_width("Hello"), 5);
        assert_eq!(str_width(""), 0);
        assert_eq!(str_width(" "), 1);
    }

    #[test]
    fn test_cjk_width() {
        // Chinese characters are 2 columns each
        assert_eq!(str_width("你好"), 4);
        assert_eq!(str_width("你好世界"), 8);

        // Japanese
        assert_eq!(str_width("月"), 2);
        assert_eq!(str_width("日本"), 4);

        // Korean
        assert_eq!(str_width("한글"), 4);
    }

    #[test]
    fn test_emoji_width() {
        // Most emoji are 2 columns
        assert_eq!(str_width("🚀"), 2);
        assert_eq!(str_width("🎉"), 2);
        assert_eq!(str_width("🚀🎉"), 4);
    }

    #[test]
    fn test_mixed_width() {
        // ASCII + CJK
        assert_eq!(str_width("Hello你好"), 5 + 4);
        assert_eq!(str_width("a你b"), 1 + 2 + 1);

        // ASCII + emoji
        assert_eq!(str_width("Hi🚀"), 2 + 2);
    }

    #[test]
    fn test_char_width() {
        assert_eq!(char_width('a'), 1);
        assert_eq!(char_width('你'), 2);
        assert_eq!(char_width('🚀'), 2);
    }

    #[test]
    fn test_zero_width() {
        // Control characters
        assert_eq!(char_width('\0'), 0);
        assert_eq!(char_width('\t'), 0); // Tab is control char, terminal handles it specially

        // Zero-width space
        assert_eq!(char_width('\u{200B}'), 0);
    }

    #[test]
    fn test_grapheme_byte_at_visual_column() {
        // ASCII: column maps to byte one-to-one; past end clamps to len.
        assert_eq!(grapheme_byte_at_visual_column("abcdef", 0), 0);
        assert_eq!(grapheme_byte_at_visual_column("abcdef", 3), 3);
        assert_eq!(grapheme_byte_at_visual_column("abcdef", 99), 6);

        // Wide CJK: each ideograph is 3 bytes, 2 columns. Clicking either
        // half of 中 resolves to its start (contains-semantics).
        let s = "中文x"; // 中(0..3) 文(3..6) x(6)
        assert_eq!(grapheme_byte_at_visual_column(s, 0), 0);
        assert_eq!(grapheme_byte_at_visual_column(s, 1), 0); // right half of 中
        assert_eq!(grapheme_byte_at_visual_column(s, 2), 3); // start of 文
        assert_eq!(grapheme_byte_at_visual_column(s, 4), 6); // the 'x'

        // Multi-codepoint clusters never split: decomposed "é" (e + U+0301,
        // 3 bytes, 1 column) and a 9-byte Thai cluster.
        assert_eq!(grapheme_byte_at_visual_column("e\u{301}z", 1), 3);
        assert_eq!(grapheme_byte_at_visual_column("ที่z", 1), 9);
    }

    /// A base character followed by `U+FE0F` is one cluster two cells wide,
    /// and the byte↔column helpers must place it there — the renderer does
    /// (issue #3956). The natively-wide `U+1F600`, which needs no selector,
    /// is the control: it has always been right.
    #[test]
    fn an_emoji_presentation_sequence_occupies_two_columns() {
        // `z` + `⚠️` + `0123`: the digits start at column 3, not 2.
        let vs16 = "z\u{26A0}\u{FE0F}0123";
        let native = "z\u{1F600}0123";
        for s in [vs16, native] {
            assert_eq!(visual_column_at_byte(s, 0), 0, "{s:?}");
            assert_eq!(visual_column_at_byte(s, 1), 1, "{s:?}");
        }

        // Byte offsets in `vs16`: z=0, U+26A0=1..4, U+FE0F=4..7, '0'=7.
        assert_eq!(visual_column_at_byte(vs16, 7), 3);
        assert_eq!(visual_column_at_byte(vs16, 8), 4);
        // Byte offsets in `native`: z=0, U+1F600=1..5, '0'=5.
        assert_eq!(visual_column_at_byte(native, 5), 3);
        assert_eq!(visual_column_at_byte(native, 6), 4);

        // The inverse agrees, and lands on cluster boundaries only: column 2
        // is the glyph's second cell, so the cluster starting at or after it
        // is the first digit.
        assert_eq!(byte_offset_at_visual_column(vs16, 1), 1);
        assert_eq!(byte_offset_at_visual_column(vs16, 2), 7);
        assert_eq!(byte_offset_at_visual_column(vs16, 3), 7);
        assert_eq!(byte_offset_at_visual_column(vs16, 4), 8);
        assert_eq!(byte_offset_at_visual_column(native, 2), 5);
        assert_eq!(byte_offset_at_visual_column(native, 3), 5);

        // A click on either cell of the glyph selects the glyph.
        assert_eq!(grapheme_byte_at_visual_column(vs16, 1), 1);
        assert_eq!(grapheme_byte_at_visual_column(vs16, 2), 1);
        assert_eq!(grapheme_byte_at_visual_column(vs16, 3), 7);
    }

    /// An offset inside a cluster has to get the same column from both
    /// helpers, or the thing this module exists to prevent is back one level
    /// down. `visual_column_of` can only measure a cut prefix (the #3285 fix
    /// cuts bytes before decoding), so that is the answer both give.
    #[test]
    fn an_offset_inside_a_cluster_measures_the_part_before_it() {
        // `z` + `⚠️` + `0123`: `U+26A0` is bytes 1..4, `U+FE0F` 4..7.
        let vs16 = "z\u{26A0}\u{FE0F}0123";
        // Before the selector: `z` plus the base on its own, which is one
        // column without the selector asking for emoji presentation.
        assert_eq!(visual_column_at_byte(vs16, 4), 2);
        // Which is what measuring the cut prefix gives, as `visual_column_of`
        // does for the same offset.
        assert_eq!(str_width(&vs16[..4]), 2);
        // And the whole cluster is still two columns once it is complete.
        assert_eq!(visual_column_at_byte(vs16, 7), 3);

        // The same for a combining mark and for a ZWJ sequence cut at its
        // joiner: the part before the offset, measured on its own — `a` and
        // the bare `u` here, two columns.
        assert_eq!(visual_column_at_byte("au\u{300}b", 2), 2);
        assert_eq!(visual_column_at_byte("\u{1F468}\u{200D}\u{1F4BB}x", 4), 2);
    }

    /// Whatever the offset, the column of the line end is the width the
    /// renderer lays the line out at. This is the equality the cursor model
    /// and the renderer disagreed on.
    #[test]
    fn the_column_at_the_end_is_the_rendered_width() {
        for s in [
            "z\u{26A0}\u{FE0F}0123",
            "ab\u{2764}\u{FE0F}cd",
            "z\u{1F600}0123",
            "abXYcd",
            "ab\u{26A0}cd",
            "abu\u{300}cd",
            "中文mixed",
        ] {
            assert_eq!(visual_column_at_byte(s, s.len()), str_width(s), "{s:?}");
        }
    }

    #[test]
    fn test_display_width_trait() {
        let s = "你好";
        assert_eq!(s.display_width(), 4);

        let string = String::from("Hello🚀");
        assert_eq!(string.display_width(), 7);
    }

    /// The line is cut at the offset before decoding. Cutting the decoded
    /// string measured the offset against text in which each invalid byte had
    /// become a three-byte U+FFFD, so a valid offset after one landed inside a
    /// character there and panicked (issue #3285).
    #[test]
    fn visual_column_of_counts_bytes_as_the_buffer_holds_them() {
        let mut bytes = vec![0xFF];
        bytes.extend_from_slice("信信\n".as_bytes());
        // Declared UTF-8, so the bytes are kept as they are rather than
        // detected as some other encoding and converted.
        let buffer = crate::model::buffer::Buffer::from_bytes_with_encoding(
            bytes,
            crate::model::encoding::Encoding::Utf8,
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
        );
        // After the invalid byte (one column) and the first 信 (two).
        assert_eq!(visual_column_of(&buffer, 4), Some(3));
        assert_eq!(visual_column_of(&buffer, 7), Some(5));
    }
}
