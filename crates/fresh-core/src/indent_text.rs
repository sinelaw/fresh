//! The text the indenters (`indent_heuristic`, `indent_rules`,
//! `indent_pattern`, `indent_pascal`) read: the editor's buffer, or the
//! bytes the web client holds.

use std::ops::Range;

/// Bytes an indenter can read by position.
pub trait IndentText {
    /// How many bytes there are.
    fn len(&self) -> usize;

    /// Whether there are none.
    fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The bytes in `range` (clamped to the text).
    fn slice_bytes(&self, range: Range<usize>) -> Vec<u8>;
}

impl IndentText for Vec<u8> {
    fn len(&self) -> usize {
        Vec::len(self)
    }

    fn slice_bytes(&self, range: Range<usize>) -> Vec<u8> {
        let end = range.end.min(Vec::len(self));
        self.get(range.start.min(end)..end)
            .unwrap_or_default()
            .to_vec()
    }
}
