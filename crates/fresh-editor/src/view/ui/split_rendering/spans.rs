//! Span / style primitive helpers used across the split renderer.
//!
//! This module is **self-sustaining**: it has no dependency on any shared
//! render-time "mega struct" and only uses ratatui + a narrow set of crate
//! primitives. Every helper takes typed inputs and returns typed outputs.

use crate::primitives::display_width::str_width;
use crate::primitives::highlighter::HighlightSpan;
use crate::view::overlay::{Overlay, OverlayFace};
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::Span;
use std::ops::Range;
use unicode_segmentation::UnicodeSegmentation;

/// Compute character-level diff between two strings, returning ranges of changed characters.
/// Returns a tuple of (old_changed_ranges, new_changed_ranges) where each range indicates
/// character indices that differ between the strings.
pub(crate) fn compute_inline_diff(
    old_text: &str,
    new_text: &str,
) -> (Vec<Range<usize>>, Vec<Range<usize>>) {
    let old_chars: Vec<char> = old_text.chars().collect();
    let new_chars: Vec<char> = new_text.chars().collect();

    let mut old_ranges = Vec::new();
    let mut new_ranges = Vec::new();

    // Find common prefix
    let prefix_len = old_chars
        .iter()
        .zip(new_chars.iter())
        .take_while(|(a, b)| a == b)
        .count();

    // Find common suffix (from the non-prefix part)
    let old_remaining = old_chars.len() - prefix_len;
    let new_remaining = new_chars.len() - prefix_len;
    let suffix_len = old_chars
        .iter()
        .rev()
        .zip(new_chars.iter().rev())
        .take(old_remaining.min(new_remaining))
        .take_while(|(a, b)| a == b)
        .count();

    // The changed range is between prefix and suffix
    let old_start = prefix_len;
    let old_end = old_chars.len().saturating_sub(suffix_len);
    let new_start = prefix_len;
    let new_end = new_chars.len().saturating_sub(suffix_len);

    if old_start < old_end {
        old_ranges.push(old_start..old_end);
    }
    if new_start < new_end {
        new_ranges.push(new_start..new_end);
    }

    (old_ranges, new_ranges)
}

/// Append a styled span to `spans` and mirror visual columns into `map`.
///
/// One map entry is pushed per visual column (not per character). The
/// visual column count is computed per **grapheme cluster** via
/// `UnicodeWidthStr::width`, not per codepoint via `char_width`, because
/// ratatui segments spans by grapheme when placing them on screen and
/// uses the same cluster width. For ZWJ emoji sequences the two differ:
/// a family emoji is one grapheme of width 2 but four codepoints of
/// width 2 each (plus three ZWJs of width 0) — summing per-codepoint
/// gives 8, which is wrong (issue #1577).
pub(super) fn push_span_with_map(
    spans: &mut Vec<Span<'static>>,
    map: &mut Vec<Option<usize>>,
    text: String,
    style: Style,
    source: Option<usize>,
) {
    if text.is_empty() {
        return;
    }
    for grapheme in text.graphemes(true) {
        let width = str_width(grapheme);
        for _ in 0..width {
            map.push(source);
        }
    }
    spans.push(Span::styled(text, style));
}

/// Debug tag style - dim/muted color to distinguish from actual content.
pub(super) fn debug_tag_style() -> Style {
    Style::default()
        .fg(Color::DarkGray)
        .add_modifier(Modifier::DIM)
}

/// Push a debug tag span (no map entries since these aren't real content).
pub(super) fn push_debug_tag(
    spans: &mut Vec<Span<'static>>,
    map: &mut Vec<Option<usize>>,
    text: String,
) {
    // A debug tag maps to no source position — it is visual-only — but it
    // still takes columns on the row, and the map has to stay as long as the
    // row is wide: measured per codepoint, a tag holding a base character plus
    // `U+FE0F` was a column short and every column after it on the row read
    // back one cell left (issue #3956). That is what `push_span_with_map`
    // already measures, so this is that function with the tag's style and no
    // source. Every tag the editor builds today is ASCII, so this pins the
    // contract rather than fixing a seen symptom.
    push_span_with_map(spans, map, text, debug_tag_style(), None);
}

/// Accumulator for building spans - collects characters with the same style
/// into a single span, flushing when the style changes. This is important for
/// proper rendering of combining characters (like Thai diacritics) which
/// must be in the same string as their base character.
pub(super) struct SpanAccumulator {
    text: String,
    style: Style,
    first_source: Option<usize>,
    /// Byte index in `text` where its last grapheme cluster begins — what
    /// [`Self::extends_last_cluster`] measures a candidate against.
    cluster_start: usize,
    /// The source byte of that cluster's *first* codepoint, which is the byte
    /// every column of the cluster maps back to.
    cluster_source: Option<usize>,
}

impl SpanAccumulator {
    pub(super) fn new() -> Self {
        Self {
            text: String::new(),
            style: Style::default(),
            first_source: None,
            cluster_start: 0,
            cluster_source: None,
        }
    }

    /// Whether `ch` belongs to the grapheme cluster the span already ends
    /// with, rather than starting one of its own.
    ///
    /// ASCII never extends a cluster here: the two rules under which it could
    /// — `\r\n`, and a GB9b Prepend before a digit — cannot reach a span,
    /// because `Buffer::set_stringn` drops any symbol holding a control
    /// character and every Prepend character is followed by a non-ASCII digit.
    /// So the common path answers without segmenting.
    fn extends_last_cluster(&mut self, ch: char) -> bool {
        if ch.is_ascii() || self.text.is_empty() {
            return false;
        }
        // Only the last cluster can grow, so only it has to be re-segmented.
        // Appended and taken off again rather than copied into a scratch
        // buffer: the string already holds the capacity, so asking does not
        // allocate once per character of a non-ASCII row.
        self.text.push(ch);
        let extends =
            crate::primitives::grapheme::grapheme_count(&self.text[self.cluster_start..]) == 1;
        self.text.pop();
        extends
    }

    /// Add a character. If the style matches, append to current span.
    /// If style differs, flush the current span first and start a new one.
    pub(super) fn push(
        &mut self,
        ch: char,
        style: Style,
        source: Option<usize>,
        spans: &mut Vec<Span<'static>>,
        map: &mut Vec<Option<usize>>,
    ) {
        // **A grapheme cluster is never cut by a style run.** A span is what
        // reaches the painter, and it measures and paints each span on its
        // own: a base character in one span and the mark or variation
        // selector that completes it in the next leaves the second a cluster
        // of nothing but marks, which has no cell of its own and is dropped —
        // the glyph loses its selector, the row loses the column that
        // selector had widened it by, and everything after it is drawn and
        // mapped one cell left (issue #3956). A continuation keeps the
        // cluster's style, which is the base's: it is one glyph, so it can
        // only have one.
        let extends = self.extends_last_cluster(ch);
        if !self.text.is_empty() && style != self.style && !extends {
            self.flush(spans, map);
        }

        // Start new accumulation if empty
        if self.text.is_empty() {
            self.style = style;
            self.first_source = source;
        }
        if !extends {
            self.cluster_start = self.text.len();
            self.cluster_source = source;
        }

        // Update map for this character's contribution to the visual
        // column span. We measure the grapheme-cluster width (via
        // `UnicodeWidthStr::width`) before and after appending `ch` and
        // push `delta` entries. This keeps zero-width combining marks
        // and ZWJ continuation codepoints at 0, widens the base
        // codepoint of a cluster by exactly the cluster's final width,
        // and — crucially for ZWJ emoji sequences — does not add 2+2+2+2
        // for a four-emoji family cluster whose real on-screen width is
        // 2. `char_width(ch)` summed per codepoint gets that wrong
        // (issue #1577).
        //
        // **Every column of a cluster maps back to the cluster's first
        // byte**, not to whichever codepoint happened to widen it. This map
        // is what a mouse press is resolved through, and a press is a press
        // on a *glyph*: `U+FE0F` widens its base from one cell to two, so
        // attributing the second cell to the selector's own byte put the
        // caret between the base and the selector — typing there split the
        // glyph and left an orphan selector behind (issue #3956). It is the
        // same guarantee `grapheme_byte_at_visual_column` states for a click
        // resolved through the buffer instead of through this map.
        //
        // **The width is the cluster's, not the run's.** Measured over the
        // whole accumulated text, `unicode-width`'s ligature rule made an
        // alef after lam (Arabic lam-alef) or a lamed after alef (Hebrew
        // alef-lamed) add no column, while the painter, which measures each
        // cluster on its own, still gives it a cell: the row's map came up a
        // column short of what was drawn, after such a pair every click
        // landed one character off, and right-to-left reordering gave up on
        // the row.
        let width_before = str_width(&self.text[self.cluster_start..]);
        self.text.push(ch);
        let width_after = str_width(&self.text[self.cluster_start..]);
        let delta = width_after.saturating_sub(width_before);
        let at = match extends {
            true => self.cluster_source,
            false => source,
        };
        for _ in 0..delta {
            map.push(at);
        }
    }

    /// Flush accumulated text as a span.
    pub(super) fn flush(&mut self, spans: &mut Vec<Span<'static>>, _map: &mut Vec<Option<usize>>) {
        if !self.text.is_empty() {
            spans.push(Span::styled(std::mem::take(&mut self.text), self.style));
            self.first_source = None;
            self.cluster_start = 0;
            self.cluster_source = None;
        }
    }
}

/// Context for tracking active spans in debug mode.
#[derive(Default)]
pub(super) struct DebugSpanTracker {
    /// Currently active highlight span (byte range)
    active_highlight: Option<Range<usize>>,
    /// Currently active overlay spans (byte ranges)
    active_overlays: Vec<Range<usize>>,
}

impl DebugSpanTracker {
    /// Get opening tags for spans that start at this byte position.
    pub(super) fn get_opening_tags(
        &mut self,
        byte_pos: Option<usize>,
        highlight_spans: &[HighlightSpan],
        viewport_overlays: &[(Overlay, Range<usize>)],
    ) -> Vec<String> {
        let mut tags = Vec::new();

        if let Some(bp) = byte_pos {
            // Check if we're entering a new highlight span
            if let Some(span) = highlight_spans.iter().find(|s| s.range.start == bp) {
                tags.push(format!("<hl:{}-{}>", span.range.start, span.range.end));
                self.active_highlight = Some(span.range.clone());
            }

            // Check if we're entering new overlay spans
            for (overlay, range) in viewport_overlays.iter() {
                if range.start == bp {
                    let overlay_type = match &overlay.face {
                        OverlayFace::Underline { .. } => "ul",
                        OverlayFace::Background { .. } => "bg",
                        OverlayFace::Foreground { .. } => "fg",
                        OverlayFace::Style { .. } => "st",
                        OverlayFace::ThemedStyle { .. } => "ts",
                    };
                    tags.push(format!("<{}:{}-{}>", overlay_type, range.start, range.end));
                    self.active_overlays.push(range.clone());
                }
            }
        }

        tags
    }

    /// Get closing tags for spans that end at this byte position.
    pub(super) fn get_closing_tags(&mut self, byte_pos: Option<usize>) -> Vec<String> {
        let mut tags = Vec::new();

        if let Some(bp) = byte_pos {
            // Check if we're exiting the active highlight span
            if let Some(ref range) = self.active_highlight {
                if bp >= range.end {
                    tags.push("</hl>".to_string());
                    self.active_highlight = None;
                }
            }

            // Check if we're exiting any overlay spans
            let mut closed_indices = Vec::new();
            for (i, range) in self.active_overlays.iter().enumerate() {
                if bp >= range.end {
                    tags.push("</ov>".to_string());
                    closed_indices.push(i);
                }
            }
            // Remove closed overlays (in reverse order to preserve indices)
            for i in closed_indices.into_iter().rev() {
                self.active_overlays.remove(i);
            }
        }

        tags
    }
}

/// The precondition every cursor walk below shares: `spans` is sorted by
/// `range.start`. A single span out of order makes the forward-only cursor
/// return `None` for every position before it, so the cells lose their
/// colour silently — there is nothing on screen that says "a span was
/// misplaced" rather than "this text has no span" (issue #3705).
///
/// Checked where the walk steps over a span, so it costs one comparison per
/// advance and fires in the frame that first traverses the inversion.
#[inline]
fn debug_assert_in_order(spans: &[HighlightSpan], stepped_over: usize) {
    debug_assert!(
        spans
            .get(stepped_over + 1)
            .is_none_or(|next| next.range.start >= spans[stepped_over].range.start),
        "highlight spans must be sorted by range.start for the cursor walk: \
         span {stepped_over} is {:?} but span {} is {:?}",
        spans[stepped_over].range,
        stepped_over + 1,
        spans[stepped_over + 1].range,
    );
}

/// Advance a cursor through sorted, non-overlapping spans to find the color at `byte_pos`.
/// Returns the color if `byte_pos` falls inside a span, and advances `cursor` past any
/// spans that end before `byte_pos` so subsequent calls are O(1) amortized.
#[inline]
pub(super) fn span_color_at(
    spans: &[HighlightSpan],
    cursor: &mut usize,
    byte_pos: usize,
) -> Option<Color> {
    span_at(spans, cursor, byte_pos).map(|span| span.color)
}

/// The highlight span covering `byte_pos`, advancing `cursor` the way
/// [`span_color_at`] does.
pub(super) fn span_at<'a>(
    spans: &'a [HighlightSpan],
    cursor: &mut usize,
    byte_pos: usize,
) -> Option<&'a HighlightSpan> {
    while *cursor < spans.len() {
        let span = &spans[*cursor];
        if span.range.end <= byte_pos {
            debug_assert_in_order(spans, *cursor);
            *cursor += 1;
        } else if span.range.start > byte_pos {
            return None;
        } else {
            return Some(span);
        }
    }
    None
}

/// Background colour and category at `byte_pos`. Returns `(bg,
/// extends_to_line_end)`.
///
/// `bg` is `Some(..)` only for the diff categories
/// (`HighlightCategory::Inserted/Deleted/Changed`), whose syntect
/// scopes (`markup.inserted/deleted/meta.diff.range`) cover an
/// entire row. `extends_to_line_end` indicates the bg should fill
/// the row past the span's end byte, so a short `+ foo` line still
/// gets a wash across the rest of the viewport's columns.
///
/// Does **not** consume the cursor — the caller still owns the
/// existing `span_info_at` walk for foreground / theme-key /
/// display-name. Cheap because spans are sorted and non-overlapping;
/// this is an O(1) peek given the same cursor `span_info_at` already
/// advanced.
#[inline]
pub(super) fn span_bg_info_at(
    spans: &[HighlightSpan],
    cursor: usize,
    byte_pos: usize,
) -> (Option<Color>, bool) {
    let Some(span) = spans.get(cursor) else {
        return (None, false);
    };
    if span.range.start > byte_pos || span.range.end <= byte_pos {
        return (None, false);
    }
    let extends = span
        .category
        .map(|c| c.bg_extends_to_line_end())
        .unwrap_or(false);
    (span.bg, extends)
}

/// Like `span_color_at` but also returns the theme key for the highlight category.
pub(super) fn span_info_at(
    spans: &[HighlightSpan],
    cursor: &mut usize,
    byte_pos: usize,
) -> (Option<Color>, Option<&'static str>, Option<&'static str>) {
    while *cursor < spans.len() {
        let span = &spans[*cursor];
        if span.range.end <= byte_pos {
            debug_assert_in_order(spans, *cursor);
            *cursor += 1;
        } else if span.range.start > byte_pos {
            return (None, None, None);
        } else {
            let theme_key = span.category.as_ref().map(|c| c.theme_key());
            let display_name = span.category.as_ref().map(|c| c.display_name());
            return (Some(span.color), theme_key, display_name);
        }
    }
    (None, None, None)
}

/// Collapse a `Vec<(char, Style)>` into run-length encoded styled spans.
pub(super) fn compress_chars(chars: Vec<(char, Style)>) -> Vec<Span<'static>> {
    if chars.is_empty() {
        return vec![];
    }

    let mut spans = Vec::new();
    let mut current_style = chars[0].1;
    let mut current_text = String::new();
    current_text.push(chars[0].0);

    for (ch, style) in chars.into_iter().skip(1) {
        if style == current_style {
            current_text.push(ch);
        } else {
            spans.push(Span::styled(current_text.clone(), current_style));
            current_text.clear();
            current_text.push(ch);
            current_style = style;
        }
    }

    spans.push(Span::styled(current_text, current_style));
    spans
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Push each `(char, style, source)` through a [`SpanAccumulator`] and
    /// return the spans and per-visual-column map it produced.
    fn accumulate(cells: &[(char, Style, usize)]) -> (Vec<Span<'static>>, Vec<Option<usize>>) {
        let mut acc = SpanAccumulator::new();
        let mut spans = Vec::new();
        let mut map = Vec::new();
        for &(ch, style, source) in cells {
            acc.push(ch, style, Some(source), &mut spans, &mut map);
        }
        acc.flush(&mut spans, &mut map);
        (spans, map)
    }

    /// A letter pair `unicode-width` measures as one ligature column when
    /// it sees them in one string — Arabic lam-alef, Hebrew alef-lamed —
    /// is two clusters, painted in two cells, so it gets two map entries.
    #[test]
    fn a_ligature_pair_keeps_a_column_per_cluster() {
        let plain = Style::default();
        // "سلام": seen, lam, alef, meem (the lam-alef in the middle).
        let (_, map) = accumulate(&[
            ('\u{0633}', plain, 0),
            ('\u{0644}', plain, 2),
            ('\u{0627}', plain, 4),
            ('\u{0645}', plain, 6),
        ]);
        assert_eq!(map, vec![Some(0), Some(2), Some(4), Some(6)]);
        // "ישראל": the alef-lamed at the end.
        let (_, map) = accumulate(&[
            ('\u{05D9}', plain, 0),
            ('\u{05E9}', plain, 2),
            ('\u{05E8}', plain, 4),
            ('\u{05D0}', plain, 6),
            ('\u{05DC}', plain, 8),
        ]);
        assert_eq!(map.len(), 5);
        assert_eq!(map[4], Some(8));
    }

    /// A style that applies to only part of a grapheme cluster must not cut
    /// the cluster in two.
    ///
    /// A span is what reaches the painter, and it paints each span on its own:
    /// `⚠` in one span and the `U+FE0F` that completes it in the next leaves
    /// the second span a cluster of nothing but a selector, which has no cell
    /// and is dropped — the glyph loses its emoji presentation, the row loses
    /// the column that presentation widened it by, and the view map that the
    /// caret is read off loses an entry (issue #3956). The editor does put a
    /// different style on the selector: it shares the base's cell but records
    /// the column *past* the cluster, which is what a column-keyed style (the
    /// cursor's cell, a column ruler) matches on.
    #[test]
    fn a_style_change_inside_a_cluster_does_not_split_it() {
        let plain = Style::default();
        let other = Style::default().bg(ratatui::style::Color::Rgb(88, 88, 88));

        // `ab` + `⚠️` + `cd`, with the selector and `c` carrying `other` —
        // the shape the cursor's own cell produces.
        let (spans, map) = accumulate(&[
            ('a', plain, 0),
            ('b', plain, 1),
            ('\u{26A0}', plain, 2),
            ('\u{FE0F}', other, 5),
            ('c', other, 8),
            ('d', plain, 9),
        ]);

        let text: String = spans.iter().map(|s| s.content.as_ref()).collect();
        assert_eq!(text, "ab\u{26A0}\u{FE0F}cd", "no codepoint may be lost");
        assert!(
            spans.iter().any(|s| s.content.contains("\u{26A0}\u{FE0F}")),
            "the cluster must stay inside one span, got {:?}",
            spans.iter().map(|s| s.content.as_ref()).collect::<Vec<_>>()
        );

        // One map entry per visual column: `a`, `b`, the glyph's two cells,
        // `c`, `d` — six columns. **Both of the glyph's cells map to the
        // cluster's first byte**, so a press on either half of it puts the
        // caret before the glyph rather than between its codepoints.
        assert_eq!(
            map,
            vec![Some(0), Some(1), Some(2), Some(2), Some(8), Some(9)]
        );
    }

    /// A debug tag contributes one map entry per visual column, so the row's
    /// map stays as long as the row is wide. Measured per codepoint a tag
    /// holding a base character plus `U+FE0F` was a column short and every
    /// column after it on the row read back one cell left. Every tag the
    /// editor builds today is ASCII, so this pins the contract rather than a
    /// symptom anyone can reach.
    #[test]
    fn a_debug_tag_contributes_one_map_entry_per_column() {
        for tag in ["[42]", "\u{26A0}\u{FE0F}", "\u{1F600}", "\u{4E2D}x"] {
            let mut spans = Vec::new();
            let mut map = Vec::new();
            push_debug_tag(&mut spans, &mut map, tag.to_string());
            assert_eq!(map.len(), str_width(tag), "{tag:?}");
            assert!(map.iter().all(|e| e.is_none()), "{tag:?}: no source bytes");
        }
    }

    /// Both cells of a wide cluster name the cluster, whichever codepoint of
    /// it widened the span and whatever the style does across it. This map is
    /// what a mouse press on a row is resolved through.
    #[test]
    fn every_column_of_a_cluster_maps_to_its_first_byte() {
        let plain = Style::default();

        // A natively-wide emoji: one codepoint, so both cells always named
        // it — the control.
        let (_, map) = accumulate(&[('a', plain, 0), ('\u{1F600}', plain, 1), ('c', plain, 5)]);
        assert_eq!(map, vec![Some(0), Some(1), Some(1), Some(5)]);

        // An emoji-presentation sequence under one style: the second cell is
        // the base's, not the selector's.
        let (_, map) = accumulate(&[
            ('a', plain, 0),
            ('\u{26A0}', plain, 1),
            ('\u{FE0F}', plain, 4),
            ('c', plain, 7),
        ]);
        assert_eq!(map, vec![Some(0), Some(1), Some(1), Some(7)]);

        // A ZWJ sequence: four codepoints, one glyph, two cells, both the
        // first codepoint's.
        let (_, map) = accumulate(&[
            ('\u{1F468}', plain, 0),
            ('\u{200D}', plain, 4),
            ('\u{1F4BB}', plain, 7),
            ('x', plain, 11),
        ]);
        assert_eq!(map, vec![Some(0), Some(0), Some(11)]);
    }

    /// The control: a natively-wide emoji, which needs no selector, is one
    /// codepoint and so cannot be split — and a style change between two
    /// separate clusters still starts a new span.
    #[test]
    fn a_style_change_between_clusters_still_splits() {
        let plain = Style::default();
        let other = Style::default().bg(ratatui::style::Color::Rgb(88, 88, 88));

        let (spans, map) = accumulate(&[('a', plain, 0), ('\u{1F600}', plain, 1), ('c', other, 5)]);

        assert_eq!(
            spans.iter().map(|s| s.content.as_ref()).collect::<Vec<_>>(),
            vec!["a\u{1F600}", "c"]
        );
        assert_eq!(map, vec![Some(0), Some(1), Some(1), Some(5)]);
    }
}
