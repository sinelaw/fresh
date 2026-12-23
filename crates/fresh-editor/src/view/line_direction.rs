//! The direction of a buffer line, as the editor draws it and as the arrow
//! keys move through it — one reading for both, so a line never shows one
//! way and moves the other.

use crate::model::buffer::Buffer;
use crate::view::folding::indent_folding::{line_end_byte_or_ceiling, line_start_byte_or_floor};
use fresh_core::bidi::{self, ParagraphMode};

/// The most of a line read to decide its direction.
const LINE_READ_LIMIT: usize = 4096;

/// The text of the line starting at `start`, up to [`LINE_READ_LIMIT`].
fn line_text(buffer: &Buffer, start: usize) -> String {
    let end = line_end_byte_or_ceiling(buffer, start).min(start.saturating_add(LINE_READ_LIMIT));
    String::from_utf8_lossy(&buffer.slice_bytes(start..end)).into_owned()
}

/// Whether the buffer line holding `byte` runs right to left under `mode`:
/// [`bidi::line_is_rtl_in`], with the lines above it read only when the line
/// has no strong character of its own.
pub fn buffer_line_rtl(buffer: &Buffer, byte: usize, mode: ParagraphMode) -> bool {
    let start = line_start_byte_or_floor(buffer, byte);
    let above = std::iter::successors(Some(start), |&s| {
        (s > 0).then(|| line_start_byte_or_floor(buffer, s - 1))
    })
    .skip(1)
    .map(|s| line_text(buffer, s));
    bidi::line_is_rtl_in(&line_text(buffer, start), mode, above)
}
