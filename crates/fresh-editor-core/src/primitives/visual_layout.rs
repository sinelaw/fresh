//! Unified visual layout calculations for text display
//!
//! This module provides consistent handling of visual column calculations
//! across all editor operations: rendering, mouse clicks, and cursor navigation.
//!
//! Key concepts:
//! - **Grapheme cluster**: the unit of a cell, and so of a column
//! - **Visual column**: screen column position accounting for cluster widths
//! - **Source byte**: Byte offset in the source buffer
//!
//! Handles:
//! - ANSI escape sequences (zero visual width)
//! - Double-width characters (CJK, emoji)
//! - Tab expansion
//! - Zero-width Unicode characters

use crate::primitives::ansi::AnsiParser;
use std::ops::Range;

/// Standard tab width for terminal display
pub const TAB_WIDTH: usize = 8;

/// Calculate tab expansion width at a given column
#[inline]
pub fn tab_expansion_width(col: usize) -> usize {
    tab_expansion_width_with(col, TAB_WIDTH)
}

/// Calculate tab expansion width at a given column for a given tab size.
///
/// A `tab_size` of 0 is treated as [`TAB_WIDTH`], so a misconfigured size
/// can never divide by zero.
#[inline]
pub fn tab_expansion_width_with(col: usize, tab_size: usize) -> usize {
    let tab_size = if tab_size == 0 { TAB_WIDTH } else { tab_size };
    tab_size - (col % tab_size)
}

/// Calculate visual width of a string, handling ANSI escapes and tabs
///
/// This is the canonical function for visual width calculation.
/// Use this instead of `str_width()` when the text may contain ANSI codes or tabs.
pub fn visual_width(s: &str, start_col: usize) -> usize {
    visual_width_with_tab_size(s, start_col, TAB_WIDTH)
}

/// [`visual_width`] with tabs expanded to `tab_size`-column stops, as the
/// editor's view pipeline expands them for a buffer.
pub fn visual_width_with_tab_size(s: &str, start_col: usize, tab_size: usize) -> usize {
    crate::counters::work::add_text_bytes_measured(s.len() as u64);
    if !s.contains('\x1b') && !s.contains('\t') {
        // Fast path: no special handling needed
        return crate::primitives::display_width::str_width(s);
    }

    let mut col = start_col;
    let mut parser = AnsiParser::new();

    // **Per grapheme cluster, as the fast path above and the renderer both
    // measure.** Summing `char_width` here instead meant the same text
    // measured differently depending on whether it held a tab or an escape:
    // a base character plus `U+FE0F` came to one column on this path and two
    // on the fast path, so a line with both a tab and such a cluster wrapped
    // a column early (issue #3956).
    for (_, cluster, width) in crate::primitives::display_width::clusters(s) {
        let mut chars = cluster.chars();
        // An escape sequence is ASCII, so each of its codepoints is a cluster
        // of its own; a cluster whose first codepoint opens or continues one
        // has no visible width. Every codepoint still goes through the parser
        // so its state machine stays in step across a multi-codepoint cluster
        // (which never holds an ESC in practice), and only the first one's
        // answer is read.
        let visible = match chars.next() {
            Some(first) => parser.parse_char(first).is_some(),
            None => false,
        };
        for ch in chars {
            let _ = parser.parse_char(ch);
        }
        if !visible {
            continue;
        }
        col += match cluster {
            "\t" => tab_expansion_width_with(col, tab_size),
            _ => width,
        };
    }

    col - start_col
}

/// How many columns of look-back from a hard cap a word-boundary split is
/// still considered acceptable. Rows shorter than `wrap_width / 2` fall
/// back to char-wrap so a boundary near the start doesn't strand most of
/// the row empty.  Matches the constant used by the renderer's
/// `apply_wrapping_transform` so virtual-line wrap and source-line wrap
/// stay aligned.
pub const WRAP_MAX_LOOKBACK: usize = 16;

/// Greedy soft-wrap of `text` into chunks whose visual width does not
/// exceed `wrap_width`.  Within each chunk, prefer to end at a UAX #29
/// word boundary that lies within `WRAP_MAX_LOOKBACK` columns of the
/// hard cap (or past `wrap_width / 2` — whichever is larger).  Falls
/// back to the hard cap when no boundary qualifies.  Always makes
/// forward progress: a single grapheme wider than `wrap_width` (e.g. a
/// double-width CJK glyph in a 1-col viewport) is emitted on its own
/// row.
///
/// Returns the byte ranges of the chunks; concatenating them recovers
/// the original input.  An empty input yields no chunks; `wrap_width`
/// of `0` degenerates to one chunk covering the whole input (the
/// caller decides how to render a zero-width row).
///
/// This is a driver over [`WrapMachine`](crate::wrap_machine::WrapMachine)
/// under the `Word` rule, so virtual-line wrapping and source-line wrapping
/// are the same algorithm by construction rather than by agreement.
pub fn wrap_str_to_width(text: &str, wrap_width: usize) -> Vec<Range<usize>> {
    use crate::wrap_machine::{WrapMachine, WrapRule};
    use fresh_core::api::{ViewTokenWire, ViewTokenWireKind};

    if text.is_empty() {
        return Vec::new();
    }
    if wrap_width == 0 {
        // A single chunk spanning the whole string (one `Range` element,
        // not a range collected into individual indices).
        return std::iter::once(0..text.len()).collect();
    }

    let tokens = vec![ViewTokenWire {
        source_offset: Some(0),
        kind: ViewTokenWireKind::Text(text.to_string()),
        style: None,
    }];
    let out = WrapMachine::run(
        tokens,
        WrapRule::Word {
            content_width: wrap_width,
            gutter_width: 0,
            hanging_indent: false,
            tab_size: TAB_WIDTH,
        },
    );

    // Each row's first content token carries the byte it starts at; the row
    // runs to wherever the next one starts.  The machine's Text chunks
    // concatenate back to the input, so the ranges tile `0..text.len()`.
    let starts: Vec<usize> = out.rows.iter().filter_map(|r| r.source_byte).collect();
    if starts.is_empty() {
        return std::iter::once(0..text.len()).collect();
    }
    starts
        .iter()
        .enumerate()
        .map(|(i, &start)| start..starts.get(i + 1).copied().unwrap_or(text.len()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::primitives::display_width::str_width;

    #[test]
    fn test_visual_width_ascii() {
        assert_eq!(visual_width("Hello", 0), 5);
        assert_eq!(visual_width("", 0), 0);
    }

    #[test]
    fn test_visual_width_with_tabs() {
        // Tab at column 0 expands to 8 spaces
        assert_eq!(visual_width("\t", 0), 8);
        // Tab at column 4 expands to 4 spaces
        assert_eq!(visual_width("1234\t", 0), 8);
        // "12" (2) + tab (6 to reach 8) = 8
        assert_eq!(visual_width("12\t", 0), 8);
    }

    #[test]
    fn test_visual_width_with_ansi() {
        // ANSI escape sequences should have zero width
        assert_eq!(visual_width("\x1b[31mRed\x1b[0m", 0), 3);
        assert_eq!(visual_width("\x1b[1;31;4mBold\x1b[0m", 0), 4);
    }

    /// A tab or an escape in the line must not change what the rest of it
    /// measures. They send this through a different walk from the fast path,
    /// and that walk summed per-codepoint widths: a base character plus
    /// `U+FE0F` came to one column there and two on the fast path, so a line
    /// holding both a tab and such a cluster wrapped a column early
    /// (issue #3956). `U+1F600` is the control — one codepoint, so both
    /// walks always agreed about it.
    #[test]
    fn a_tab_or_an_escape_does_not_change_what_a_cluster_measures() {
        for glyph in ["\u{26A0}\u{FE0F}", "\u{1F600}", "\u{4E2D}"] {
            let alone = visual_width(glyph, 0);
            assert_eq!(alone, 2, "{glyph:?}");
            // A tab ahead of it puts the measure on the slow path.
            assert_eq!(
                visual_width(&format!("\t{glyph}"), 0),
                8 + alone,
                "{glyph:?} after a tab"
            );
            // So does an escape sequence, which is itself zero columns.
            assert_eq!(
                visual_width(&format!("\x1b[31m{glyph}\x1b[0m"), 0),
                alone,
                "{glyph:?} inside an escape"
            );
        }
    }

    #[test]
    fn test_visual_width_cjk() {
        // CJK characters are 2 columns each
        assert_eq!(visual_width("你好", 0), 4);
        assert_eq!(visual_width("Hello你好", 0), 9);
    }

    fn collect_chunks<'a>(text: &'a str, chunks: &[Range<usize>]) -> Vec<&'a str> {
        chunks.iter().map(|r| &text[r.clone()]).collect()
    }

    #[test]
    fn wrap_str_to_width_empty_input_yields_no_chunks() {
        assert!(wrap_str_to_width("", 10).is_empty());
    }

    #[test]
    fn wrap_str_to_width_short_text_fits_in_one_chunk() {
        let chunks = wrap_str_to_width("hello", 80);
        assert_eq!(chunks.len(), 1);
        assert_eq!(&"hello"[chunks[0].clone()], "hello");
    }

    #[test]
    fn wrap_str_to_width_no_word_boundaries_falls_back_to_hard_cap() {
        // 64 of the same char — no word boundary — must hard-cap at 32.
        let text: String = std::iter::repeat_n('A', 64).collect();
        let chunks = wrap_str_to_width(&text, 32);
        assert_eq!(chunks.len(), 2);
        assert_eq!(chunks[0].len(), 32);
        assert_eq!(chunks[1].len(), 32);
    }

    #[test]
    fn wrap_str_to_width_prefers_word_boundary_over_mid_word_break() {
        // Two words: "hello world" — wrap at width 8.  Hard cap would
        // split mid-word at "hello wo|rld"; the helper should prefer the
        // boundary at the space and emit "hello |world" instead.
        let text = "hello world";
        let chunks = wrap_str_to_width(text, 8);
        let pieces = collect_chunks(text, &chunks);
        assert_eq!(pieces, vec!["hello ", "world"]);
    }

    #[test]
    fn wrap_str_to_width_handles_double_width_chars() {
        // "世界你好" — each glyph is width 2.  At width 4, two glyphs fit.
        let text = "世界你好";
        let chunks = wrap_str_to_width(text, 4);
        let pieces = collect_chunks(text, &chunks);
        assert_eq!(pieces, vec!["世界", "你好"]);
    }

    #[test]
    fn wrap_str_to_width_progress_for_oversized_grapheme() {
        // Double-width glyph in a 1-col viewport: emit on its own row so
        // we don't loop forever.
        let chunks = wrap_str_to_width("世", 1);
        assert_eq!(chunks.len(), 1);
        assert_eq!(&"世"[chunks[0].clone()], "世");
    }

    #[test]
    fn wrap_str_to_width_breaks_at_word_boundary_inside_url() {
        // UAX #29 treats '/', '.', and '-' as word boundaries inside a
        // URL.  Wrapping "https://example.com/very-long-path/file" at
        // width 24 should not split "very" mid-word: a boundary exists
        // at byte 24 (right after "very", before "-long-path/file"), so
        // the helper should pick it.
        let text = "https://example.com/very-long-path/file";
        let chunks = wrap_str_to_width(text, 24);

        // Round-trip + width invariants.
        let mut acc = String::new();
        for r in &chunks {
            let piece = &text[r.clone()];
            assert!(str_width(piece) <= 24, "chunk over width: {piece:?}");
            acc.push_str(piece);
        }
        assert_eq!(acc, text);

        // No chunk should split a UAX #29 alphabetic word in half — the
        // boundary right after "very" must be honoured.
        assert!(
            !text[chunks[0].clone()].ends_with("ver"),
            "first chunk truncated 'very' mid-word: {:?}",
            &text[chunks[0].clone()],
        );
        assert!(
            text[chunks[0].clone()].ends_with("very"),
            "first chunk should end at the word boundary right after \
             'very': {:?}",
            &text[chunks[0].clone()],
        );
    }

    #[test]
    fn wrap_str_to_width_round_trips_input() {
        // Property-flavoured spot check: chunks should always tile the input.
        let text = "the quick brown fox jumps over the lazy dog. \
                    the quick brown fox jumps over the lazy dog.";
        for w in [8usize, 10, 16, 25, 40] {
            let chunks = wrap_str_to_width(text, w);
            let mut acc = String::new();
            for r in &chunks {
                let piece = &text[r.clone()];
                assert!(
                    str_width(piece) <= w,
                    "chunk over width at w={w}: {piece:?}"
                );
                acc.push_str(piece);
            }
            assert_eq!(acc, text, "round-trip mismatch at w={w}");
        }
    }
}
