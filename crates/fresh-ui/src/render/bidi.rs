//! Bidirectional text for one painted row (UAX #9).
//!
//! A text run is stored and edited in logical order; this decides where each
//! of a row's grapheme clusters is drawn. Paint emits clusters in visual
//! order, and the caret, selection and press-to-caret mappings go through the
//! same layout, so a right-to-left label, prompt input or list entry is drawn
//! and edited the way it reads.
//!
//! A row's base direction is its text's first strong character; a row with
//! none takes the UI's direction ([`set_ui_rtl`]). Rows with no
//! right-to-left content in a left-to-right row cost one scan and are left
//! alone.
//!
//! The UI direction also mirrors layout (see `layout.rs`): with it on, every
//! row box places its children from the right.

use std::ops::Range;
use std::sync::atomic::{AtomicBool, Ordering};

use unicode_bidi::{bidi_class, BidiClass, BidiInfo, Level, ParagraphBidiInfo};
use unicode_segmentation::UnicodeSegmentation;
use unicode_width::UnicodeWidthStr;

// The same table the editor's buffer and terminal pane shape with; this crate
// does not depend on `fresh-core`, so the module is compiled in here too.
#[path = "../../../fresh-core/src/arabic_shaping.rs"]
#[allow(dead_code)]
mod arabic_shaping;

static UI_RTL: AtomicBool = AtomicBool::new(false);
static ENABLED: AtomicBool = AtomicBool::new(true);

/// Lay the user interface out right to left (mirrored boxes and layers).
pub fn set_ui_rtl(on: bool) {
    UI_RTL.store(on, Ordering::Relaxed);
}

/// Whether the user interface is laid out right to left.
pub fn ui_rtl() -> bool {
    UI_RTL.load(Ordering::Relaxed)
}

thread_local! {
    static NODE_DIR: std::cell::Cell<Option<bool>> = const { std::cell::Cell::new(None) };
}

/// Run `f` with text falling back to `dir` rather than the UI's direction:
/// what the framework wraps around every call into a render object that
/// sits under a node with a direction of its own ([`crate::Node::direction`]).
pub(crate) fn in_direction<T>(dir: Option<bool>, f: impl FnOnce() -> T) -> T {
    /// Puts the enclosing direction back however `f` leaves, unwinding
    /// included, so a panicking paint cannot leave the next node drawn in
    /// this one's direction.
    struct Restore(Option<bool>);
    impl Drop for Restore {
        fn drop(&mut self) {
            NODE_DIR.with(|d| d.set(self.0));
        }
    }
    let _restore = Restore(NODE_DIR.with(|d| d.replace(dir)));
    f()
}

/// The direction text with no strong character of its own takes, and the
/// side a row of text starts on: the direction of the node being drawn,
/// where it names one, else the UI's.
pub fn text_rtl() -> bool {
    NODE_DIR.with(|d| d.get()).unwrap_or_else(ui_rtl)
}

/// Turn reordering of text rows on or off.
pub fn set_enabled(on: bool) {
    ENABLED.store(on, Ordering::Relaxed);
}

fn is_rtl_strong(c: char) -> bool {
    matches!(
        bidi_class(c),
        BidiClass::R | BidiClass::AL | BidiClass::RLE | BidiClass::RLO | BidiClass::RLI
    )
}

pub fn has_rtl(text: &str) -> bool {
    !text.is_ascii() && text.chars().any(|c| !c.is_ascii() && is_rtl_strong(c))
}

/// The base direction of a row of interface text: its first strong
/// character's (HTML `dir=auto`), or the UI's when it has none. An English
/// label or file name in a Hebrew UI then keeps its punctuation and its
/// ellipsis where they belong; *where* the row sits (start-aligned on the
/// UI's side) is the layout's business, not the paragraph's.
pub fn base_rtl(text: &str) -> bool {
    for c in text.chars() {
        match bidi_class(c) {
            BidiClass::L | BidiClass::LRE | BidiClass::LRO | BidiClass::LRI => return false,
            BidiClass::R | BidiClass::AL | BidiClass::RLE | BidiClass::RLO | BidiClass::RLI => {
                return true
            }
            _ => {}
        }
    }
    text_rtl()
}

/// One grapheme cluster of a row, where it is drawn.
#[derive(Debug, Clone)]
pub struct Cell {
    /// Bytes of the cluster, in the string the row was laid out from.
    pub bytes: Range<usize>,
    /// First column (relative to the row's own start).
    pub col: u16,
    /// Columns it covers.
    pub width: u16,
    /// Drawn at a right-to-left level (its glyph mirrors).
    pub rtl: bool,
}

/// A row of text in visual order.
#[derive(Debug, Clone)]
pub struct RowLayout {
    /// The row's base direction.
    pub rtl: bool,
    /// Clusters in visual (left-to-right on screen) order.
    pub cells: Vec<Cell>,
    /// Total columns.
    pub width: u16,
}

/// Lay out `text[range]` visually, columns starting at `start_col`. `rtl`:
/// the paragraph direction, when the caller already knows it. `None` when
/// the row displays in logical order.
pub fn layout(
    text: &str,
    range: Range<usize>,
    start_col: u16,
    rtl: Option<bool>,
) -> Option<RowLayout> {
    if !ENABLED.load(Ordering::Relaxed) {
        return None;
    }
    let slice = text.get(range.clone())?;
    let rtl = rtl.unwrap_or_else(|| base_rtl(slice));
    if !rtl && !has_rtl(slice) {
        return None;
    }
    let mut clusters: Vec<(Range<usize>, u16)> = Vec::new();
    for (i, g) in slice.grapheme_indices(true) {
        let w = UnicodeWidthStr::width(g) as u16;
        clusters.push((range.start + i..range.start + i + g.len(), w));
    }
    if clusters.is_empty() {
        return Some(RowLayout {
            rtl,
            cells: Vec::new(),
            width: 0,
        });
    }
    let base = if rtl { Level::rtl() } else { Level::ltr() };
    let info = ParagraphBidiInfo::new(slice, Some(base));
    let levels = info.reordered_levels(0..slice.len());
    let unit_levels: Vec<Level> = clusters
        .iter()
        .map(|(r, _)| levels[r.start - range.start])
        .collect();
    let order = BidiInfo::reorder_visual(&unit_levels);
    let mut col = start_col;
    let mut cells = Vec::with_capacity(order.len());
    for li in order {
        let (bytes, w) = clusters[li].clone();
        cells.push(Cell {
            bytes,
            col,
            width: w,
            rtl: unit_levels[li].is_rtl(),
        });
        col = col.saturating_add(w);
    }
    Some(RowLayout {
        rtl,
        cells,
        width: col - start_col,
    })
}

impl RowLayout {
    /// Where a caret at byte `b` is drawn. A caret belongs with the
    /// character it follows (typing appends there): beside a right-to-left
    /// character that is its left edge, beside a left-to-right one its
    /// right edge; with nothing before it, the leading edge of the character
    /// after it; on an empty row, the row's start.
    pub fn caret_col(&self, b: usize, row_start_col: u16) -> u16 {
        self.caret_cell(b, row_start_col as i32).max(0) as u16
    }

    /// The cell a block caret at byte `b` covers: the character at `b`
    /// (what the caret is before), as a terminal cursor does in either
    /// direction; at the end, the cell just past the last character on the
    /// side the text grows towards (left of a right-to-left character). On an
    /// empty right-to-left row, the cell before the row start: right-aligned
    /// text grows leftwards from the edge. Can be `-1`.
    pub fn caret_cell(&self, b: usize, row_start_col: i32) -> i32 {
        if let Some(c) = self.cells.iter().find(|c| c.bytes.start == b) {
            return c.col as i32;
        }
        if let Some(c) = self.cells.iter().find(|c| c.bytes.end == b) {
            return if c.rtl {
                c.col as i32 - 1
            } else {
                (c.col + c.width) as i32
            };
        }
        if self.rtl {
            row_start_col + self.width as i32 - 1
        } else {
            row_start_col
        }
    }

    /// Column spans the bytes `range` cover, merged where adjacent.
    pub fn spans(&self, range: Range<usize>) -> Vec<Range<u16>> {
        let mut out: Vec<Range<u16>> = Vec::new();
        for c in &self.cells {
            if c.bytes.start >= range.start && c.bytes.end <= range.end && c.width > 0 {
                let span = c.col..c.col + c.width;
                match out.last_mut() {
                    Some(last) if last.end == span.start => last.end = span.end,
                    _ => out.push(span),
                }
            }
        }
        out
    }

    /// The byte a press at column `col` puts the caret at: before the
    /// character pressed, in logical order. Past either end of the text,
    /// the logical end on the side the paragraph ends.
    pub fn byte_at(&self, col: i32, row_bytes: Range<usize>) -> usize {
        for c in &self.cells {
            if col >= c.col as i32 && col < (c.col + c.width) as i32 {
                return c.bytes.start;
            }
        }
        let left = self.cells.first().map(|c| c.col as i32).unwrap_or(0);
        let past_left = col < left;
        // The paragraph's end is on its left when it is right to left.
        if past_left == self.rtl {
            row_bytes.end
        } else {
            row_bytes.start
        }
    }
}

impl RowLayout {
    /// What each cluster of `text` shows: its Arabic contextual form where it
    /// has one, else its own text (mirrored at a right-to-left level). In
    /// visual order, one entry per cell of [`RowLayout::cells`].
    pub fn glyphs<'a>(&self, text: &'a str) -> Vec<std::borrow::Cow<'a, str>> {
        use std::borrow::Cow;
        let mut logical: Vec<usize> = (0..self.cells.len()).collect();
        logical.sort_by_key(|&i| self.cells[i].bytes.start);
        let units: Vec<&str> = logical
            .iter()
            .map(|&i| &text[self.cells[i].bytes.clone()])
            .collect();
        let shaped = arabic_shaping::shape_units(&units);
        let mut by_cell: Vec<Option<String>> = vec![None; self.cells.len()];
        if let Some(s) = shaped {
            for (k, &i) in logical.iter().enumerate() {
                by_cell[i] = Some(s[k].clone());
            }
        }
        self.cells
            .iter()
            .zip(by_cell)
            .map(|(c, s)| {
                let g: Cow<'a, str> = match s {
                    Some(s) => Cow::Owned(s),
                    None => Cow::Borrowed(&text[c.bytes.clone()]),
                };
                if c.rtl {
                    Cow::Owned(mirror(&g))
                } else {
                    g
                }
            })
            .collect()
    }
}

/// `s` mirrored glyph by glyph (rule L4), for a right-to-left cluster.
pub fn mirror(s: &str) -> String {
    s.chars()
        .map(|c| unicode_bidi_mirroring::get_mirrored(c).unwrap_or(c))
        .collect()
}

/// `text` in visual order (mirrored where right to left), for a row painted
/// as one plain string. `None` when it is already in display order.
pub fn visual(text: &str) -> Option<String> {
    let l = layout(text, 0..text.len(), 0, None)?;
    Some(l.glyphs(text).concat())
}
