//! Display width calculation for Unicode text.
//!
//! The single source of truth for "how many terminal columns does this text
//! occupy", backed by the `unicode-width` crate. Used for cursor positioning,
//! line wrapping, and UI layout with CJK characters, emoji, and other
//! double-width or zero-width characters.
//!
//! This lives in `fresh-core` so that both the editor (layout/rendering) and
//! the plugin runtime (the `charWidth` / `stringWidth` plugin APIs) compute
//! width with the *same* logic — plugins must not re-derive their own width
//! tables, or their measurements drift from how the editor actually lays out
//! cells.

use unicode_segmentation::UnicodeSegmentation;
use unicode_width::{UnicodeWidthChar, UnicodeWidthStr};

/// Display width of a single character, in terminal columns.
///
/// Returns 0 for control and zero-width characters, 2 for CJK/fullwidth
/// characters and most emoji, and 1 for everything else.
///
/// **A column is not a character.** A `char` is only the right unit when the
/// caller genuinely means one codepoint (the `charWidth` plugin API); the unit
/// a terminal lays out is the grapheme cluster, and summing this over a string
/// is not the same number — see [`cluster_width`]. For a whole string use
/// [`str_width`], and to walk one cell at a time use [`clusters`].
#[inline]
pub fn char_width(c: char) -> usize {
    // unicode_width returns None for control characters.
    c.width().unwrap_or(0)
}

/// Display width of a string, in terminal columns, as `unicode-width`
/// measures it. Use this instead of `.chars().count()` for visual layout.
///
/// Usually this is the sum of the string's grapheme clusters' widths, but
/// not always, so do not rely on the equality — see [`clusters`], which
/// names the two families where it fails.
#[inline]
pub fn str_width(s: &str) -> usize {
    s.width()
}

/// Display width of one grapheme cluster, in terminal columns.
///
/// **This is the unit of a terminal cell, and where the tree should ask how
/// wide one is.** A cluster can be wider than its codepoints add up to:
/// `U+FE0F` (VARIATION
/// SELECTOR-16) asks for emoji presentation, which terminals draw in two
/// cells, so `"\u{26A0}\u{FE0F}"` (`⚠️`) is two columns while its codepoints
/// are 1 (`U+26A0`) + 0 (the selector). Summing [`char_width`] over a string
/// cannot see that, and a column model that did disagreed with the renderer
/// about every cell after such a sequence (issue #3956).
///
/// Control characters keep [`char_width`]'s zero rather than `unicode-width`'s
/// one: the editor gives none of them a cell of their own — tabs are expanded
/// to the next tab stop by the view pipeline and escape sequences are consumed
/// by the ANSI parser — and a cluster that is nothing but zero-width
/// characters (a lone combining mark, a joiner, a selector with no base) has
/// no cell for it to go in.
#[inline]
pub fn cluster_width(cluster: &str) -> usize {
    // Only a cluster with something visible in it gets `unicode-width`'s
    // measure of the whole cluster; one made entirely of zero-width or
    // control characters stays at zero, which is what `char_width` says of
    // each of them.
    match cluster.chars().any(|c| char_width(c) > 0) {
        true => str_width(cluster),
        false => 0,
    }
}

/// The grapheme clusters of `s` as `(byte offset, cluster, width in columns)`,
/// in order.
///
/// Walk this rather than `s.chars()` wherever the running total is a *column*,
/// because the cell is what a column counts and the cluster is what a cell
/// holds. Summing [`char_width`] instead counts a cluster at what its
/// codepoints add up to, which is a different number for every sequence that
/// is one glyph made of several codepoints (issue #3956).
///
/// **The total is not always [`str_width`] of `s`**, and nothing should be
/// written as if it were. `unicode-width` measures a *string* by its clusters
/// with two exceptions, and they pull in opposite directions:
///
/// * a control character is one column to it and none here, per
///   [`cluster_width`] — so `"a\tb"` is 3 there and 2 by cluster;
/// * a ligature that forms across cluster boundaries is one column to it and
///   one per cluster here — so Arabic lam-alef `"\u{644}\u{627}"` is 1 there
///   and 2 by cluster.
///
/// The per-cluster total is the one a *column* should use: it is what the
/// renderer, which paints a cell per cluster, puts on the screen. The editor
/// still measures whole lines with [`str_width`] in places, so a line of
/// lam-alef ligatures is measured narrower than it is painted — a defect of
/// the same family as #3956 with the opposite sign, and one this does not
/// address.
#[inline]
pub fn clusters(s: &str) -> impl Iterator<Item = (usize, &str, usize)> {
    match s.is_ascii() {
        true => Clusters::Ascii { s, at: 0 },
        false => Clusters::Segmented(s.grapheme_indices(true)),
    }
}

/// The longest prefix of `s` that fits in `cols` columns, with the columns it
/// uses, measured per cluster.
///
/// A cluster that would straddle the edge is left out whole: the prefix never
/// ends between a base character and the marks or variation selector that
/// share its cell, and is never wider than asked. Both are what a caller
/// cutting text to a budget wants — a label, a padded cell, a window into a
/// row — and measuring the codepoints instead let a base plus `U+FE0F` in at
/// one column where it is drawn in two, so the result came back a column over
/// its budget for every such sequence (issue #3956).
#[inline]
pub fn prefix_within_cols(s: &str, cols: usize) -> (&str, usize) {
    let mut used = 0;
    for (at, _, width) in clusters(s) {
        if used + width > cols {
            return (&s[..at], used);
        }
        used += width;
    }
    (s, used)
}

/// Each `char` of `s` with the column cost of the cluster it belongs to: the
/// cluster's width on the cluster's first codepoint, and 0 on the rest.
///
/// For walks whose index is a character but whose running total is a column —
/// an array with one entry per codepoint, a window remembered as a character
/// count. Giving each codepoint its own width instead counted a base character
/// plus `U+FE0F` as one column where it is drawn in two (issue #3956); a
/// continuation costing nothing also keeps a cluster whole in such a walk,
/// because it is always taken alongside its base.
#[inline]
pub fn cluster_char_widths(s: &str) -> impl Iterator<Item = (char, usize)> + '_ {
    clusters(s).flat_map(|(_, cluster, width)| {
        cluster.chars().enumerate().map(move |(i, ch)| match i {
            0 => (ch, width),
            _ => (ch, 0),
        })
    })
}

/// The two ways to walk [`clusters`].
///
/// Segmentation is the general answer and costs around 14 ns a cluster, which
/// is real money on a path that measures every row of every frame — and this
/// is such a path, through `visual_width_with_tab_size`. An all-ASCII string
/// does not need it: of the UAX #29 rules, only GB3 (`CR LF`) can join two
/// ASCII characters. Every other joining rule — a combining mark, a joiner, a
/// variation selector, a Hangul jamo, a regional indicator, a prepended
/// concatenation mark — needs a codepoint above `U+007F` to apply, so none of
/// them can reach a string that is ASCII throughout. A byte scan that honours
/// GB3 therefore yields exactly what the segmenter yields, and `str::is_ascii`
/// is a vectorised scan that costs nothing to ask.
enum Clusters<'a> {
    Ascii { s: &'a str, at: usize },
    Segmented(unicode_segmentation::GraphemeIndices<'a>),
}

impl<'a> Iterator for Clusters<'a> {
    type Item = (usize, &'a str, usize);

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Clusters::Ascii { s, at } => {
                let s: &'a str = s;
                let start = *at;
                let &first = s.as_bytes().get(start)?;
                let len = match first == b'\r' && s.as_bytes().get(start + 1) == Some(&b'\n') {
                    true => 2,
                    false => 1,
                };
                *at = start + len;
                // Both halves of `CR LF` are control characters, so the pair
                // has no cell to go in — which is what `cluster_width` says of
                // it, and of every other ASCII control character.
                let width = match len {
                    1 => char_width(first as char),
                    _ => 0,
                };
                Some((start, &s[start..start + len], width))
            }
            Clusters::Segmented(graphemes) => graphemes
                .next()
                .map(|(at, cluster)| (at, cluster, cluster_width(cluster))),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ascii() {
        assert_eq!(str_width("Hello"), 5);
        assert_eq!(str_width(""), 0);
        assert_eq!(char_width('a'), 1);
    }

    #[test]
    fn cjk_and_emoji_are_two_columns() {
        assert_eq!(char_width('你'), 2);
        assert_eq!(char_width('🚀'), 2);
        assert_eq!(str_width("你好"), 4);
        assert_eq!(str_width("Hi🚀"), 4);
    }

    #[test]
    fn control_and_zero_width_are_zero() {
        assert_eq!(char_width('\0'), 0);
        assert_eq!(char_width('\t'), 0);
        assert_eq!(char_width('\u{200B}'), 0); // zero-width space
    }

    /// `U+FE0F` asks for emoji presentation, which is two cells wide — a
    /// cluster wider than the sum of its codepoints, which is what made the
    /// renderer and the column model disagree (issue #3956).
    #[test]
    fn an_emoji_presentation_sequence_is_two_columns() {
        let per_char = |s: &str| s.chars().map(char_width).sum::<usize>();

        for base in ["\u{26A0}", "\u{2764}"] {
            let seq = format!("{base}\u{FE0F}");
            assert_eq!(cluster_width(&seq), 2, "{seq:?}");
            assert_eq!(str_width(&seq), 2, "{seq:?}");
            // The per-codepoint sum is the number this exists to replace.
            assert_eq!(per_char(&seq), 1, "{seq:?}");
            // The base on its own, and with the text-presentation selector,
            // stays one column.
            assert_eq!(cluster_width(base), 1, "{base:?}");
            assert_eq!(cluster_width(&format!("{base}\u{FE0E}")), 1, "{base:?}");
        }

        // A natively-wide emoji needs no selector and is unaffected.
        assert_eq!(cluster_width("\u{1F600}"), 2);
    }

    #[test]
    fn a_cluster_is_as_wide_as_its_glyph() {
        // One cell for a base and its combining marks, two for East Asian
        // wide, zero for a cluster that is nothing but marks.
        assert_eq!(cluster_width("u\u{300}"), 1);
        assert_eq!(cluster_width("ที่"), 1);
        assert_eq!(cluster_width("中"), 2);
        assert_eq!(cluster_width("\u{300}"), 0);
        assert_eq!(cluster_width("\u{FE0F}"), 0);
        assert_eq!(cluster_width("\u{200D}"), 0);
        // A ZWJ sequence is one glyph, not one per codepoint.
        assert_eq!(cluster_width("\u{1F468}\u{200D}\u{1F4BB}"), 2);
        // Control characters get no cell of their own here, as `char_width`
        // says — `unicode-width` would measure each of these as one.
        assert_eq!(cluster_width("\t"), 0);
        assert_eq!(cluster_width("\r\n"), 0);
        assert_eq!(cluster_width("\u{1}"), 0);
    }

    /// [`clusters`] yields the cluster boundaries in order, and for ordinary
    /// text its widths total [`str_width`] — the measure the renderer lays a
    /// run out at.
    #[test]
    fn walking_clusters_totals_the_string_width() {
        for s in [
            "hello",
            "z\u{26A0}\u{FE0F}0123",
            "z\u{1F600}0123",
            "ab\u{2764}\u{FE0F}cd\u{300}ef",
            "中文mixed",
            "\u{1F468}\u{200D}\u{1F4BB}x",
            "",
        ] {
            let total: usize = clusters(s).map(|(_, _, w)| w).sum();
            assert_eq!(total, str_width(s), "{s:?}");
            // And the offsets it yields are the cluster boundaries, in order.
            let mut next = 0;
            for (at, cluster, _) in clusters(s) {
                assert_eq!(at, next, "{s:?}");
                next += cluster.len();
            }
            assert_eq!(next, s.len(), "{s:?}");
        }
    }

    /// Where that total is *not* `str_width`, pinned so the exceptions in
    /// [`clusters`]'s documentation stay true of the code. Both are real text
    /// and they pull in opposite directions, which is why the equality must
    /// not be relied on.
    #[test]
    fn the_cluster_total_and_the_string_width_part_company_two_ways() {
        let total = |s: &str| clusters(s).map(|(_, _, w)| w).sum::<usize>();

        // A control character is a column to `unicode-width` and none here.
        for s in ["\t", "a\tb", "\r\n", "\u{1}"] {
            assert!(total(s) < str_width(s), "{s:?}");
        }

        // A ligature that forms across cluster boundaries is one column to
        // `unicode-width` and one per cluster here. Arabic lam-alef, Hebrew
        // alef-lamed, and a Lisu tone pair.
        for s in [
            "\u{644}\u{627}",
            "\u{5D0}\u{200D}\u{5DC}",
            "\u{A4F8}\u{A4FC}",
        ] {
            assert_eq!(str_width(s), 1, "{s:?}");
            assert!(total(s) > 1, "{s:?}");
        }
    }

    /// A guard, not a reproducer: [`clusters`] walks an all-ASCII string by
    /// bytes instead of segmenting it, and has to agree with the segmenter
    /// cluster for cluster. `CR LF` is the one place they could differ —
    /// GB3 joins it where a naive byte walk would not.
    #[test]
    fn the_ascii_walk_agrees_with_the_segmenter() {
        let segmented = |s: &str| -> Vec<(usize, String, usize)> {
            s.grapheme_indices(true)
                .map(|(at, c)| (at, c.to_string(), cluster_width(c)))
                .collect()
        };
        let walked = |s: &str| -> Vec<(usize, String, usize)> {
            clusters(s)
                .map(|(at, c, w)| (at, c.to_string(), w))
                .collect()
        };
        for s in [
            "",
            "hello",
            "\t\tindented",
            "a\r\nb",
            "\r\n",
            "\r",
            "\n\r",
            "a\0b\u{7f}c",
            "// a comment, with punctuation!",
        ] {
            assert!(s.is_ascii(), "{s:?}");
            assert_eq!(walked(s), segmented(s), "{s:?}");
        }
    }

    /// A budget is in cells, so the prefix that fits one is measured per
    /// cluster, and a cluster that would straddle the edge is left out whole.
    #[test]
    fn a_prefix_fits_its_budget_in_whole_clusters() {
        let row = "ab\u{26A0}\u{FE0F}cd";
        // The glyph covers columns 2 and 3, so a budget of 2 or 3 stops
        // before it and a budget of 4 takes it.
        assert_eq!(prefix_within_cols(row, 2), ("ab", 2));
        assert_eq!(prefix_within_cols(row, 3), ("ab", 2));
        assert_eq!(prefix_within_cols(row, 4), ("ab\u{26A0}\u{FE0F}", 4));
        assert_eq!(prefix_within_cols(row, 0), ("", 0));
        assert_eq!(prefix_within_cols(row, 99), (row, 6));
        // Never between a base and its selector, whatever the budget.
        for cols in 0..=8 {
            let (prefix, used) = prefix_within_cols(row, cols);
            assert!(used <= cols, "{cols}: {used} columns used");
            assert!(
                !prefix.ends_with('\u{26A0}'),
                "{cols}: cut off the selector"
            );
        }
    }
}
