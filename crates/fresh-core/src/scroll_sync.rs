//! How two panes scrolled together follow each other: the editor's
//! scroll-sync groups (`createScrollSyncGroup` / `setScrollSyncAnchors`) and
//! the web client's (through its WebAssembly module), from these functions.
//!
//! Two panes showing different texts (a comparison) map a line of one to the
//! other through the anchors that pair their lines
//! ([`map_through_anchors`]); unwrapped, they go row for row, the filler
//! rows that keep their matching lines level counted ([`flat_partner_top`]).
//! Two panes showing the same text laid out
//! differently (markdown's source beside its rendered document) are lined up
//! in visual rows ([`partner_top`]): each pane's rows per line, its top row,
//! its height, and which of them leads say where the other's top goes. A
//! "row" is whatever unit both panes measure in (a terminal's rows, a page's
//! pixels).

/// `line` on one side mapped to the other through `anchors`, each
/// `(this side, other side)`, ordered by this side: from the last anchor at
/// or above it (with none, from the top of both), line for line — but never
/// past the next anchor's line on the other side. Between two anchors the
/// other side may have fewer lines (a change only this side has): it holds
/// at the edge of the change until this side reaches the anchor after it,
/// rather than running on into lines that don't match.
pub fn map_through_anchors(
    anchors: impl Iterator<Item = (usize, usize)> + Clone,
    line: usize,
) -> usize {
    let (from, to) = anchors
        .clone()
        .filter(|(this, _)| *this <= line)
        .last()
        .unwrap_or((0, 0));
    let mapped = to.saturating_add(line - from);
    match anchors.into_iter().find(|(this, _)| *this > line) {
        Some((_, next)) => mapped.min(next.max(to)),
        None => mapped,
    }
}

/// The partner's top row for a comparison's pane whose top row is `top`: two
/// panes showing different texts, each drawing one row per line plus its
/// virtual lines' rows, where filler rows (virtual lines) keep the lines that
/// match level. Rows count the fillers, so a pane's top can be one of them.
///
/// `anchors` pair the rows the two sides' anchored lines' text is drawn on
/// (a layout's [`FlatLines::text_row`]), each `(this side, other side)`,
/// ordered by this side; `other_rows` is the partner's rows in all. From the
/// last anchor at or above `top` the partner moves row for row (with no
/// anchor above, from the top of both), never past the next anchor's row
/// ([`map_through_anchors`], in rows). Fillers that keep the panes level make
/// that the same row in both.
///
/// The two sides can end a row apart — one file ends with a newline, so it
/// has an empty last line the other lacks — and both at their last page
/// would then stand a row out of step. So the partner goes where the rows
/// say, past its own last page if it must (blank rows below its end), so
/// long as a row of it stays in view.
pub fn flat_partner_top(
    anchors: impl Iterator<Item = (usize, usize)> + Clone,
    top: usize,
    other_rows: usize,
) -> usize {
    map_through_anchors(anchors, top).min(other_rows.saturating_sub(1))
}

/// An unwrapped pane's rows given line by line (the web client's): each
/// line's rows — the virtual lines drawn above its text, its text, those
/// drawn below it — and how many of them are above its text. A line drawn
/// as part of the one above it takes none.
pub struct FlatLines {
    rows: LineRows,
    above: Vec<u32>,
}

impl FlatLines {
    /// From each line's `(rows, rows above its text)`.
    pub fn new(lines: &[(u32, u32)]) -> Self {
        let rows: Vec<u32> = lines.iter().map(|(rows, _)| *rows).collect();
        FlatLines {
            rows: LineRows::new(&rows),
            above: lines.iter().map(|(_, above)| *above).collect(),
        }
    }

    /// The rows of the whole text.
    pub fn total_rows(&self) -> usize {
        self.rows.total_rows() as usize
    }

    /// The row `line`'s text is drawn on (past the last line: the end).
    pub fn text_row(&self, line: usize) -> usize {
        let first = self.rows.line_first_row(line);
        let above = self
            .above
            .get(line)
            .copied()
            .unwrap_or(0)
            .min(self.rows.line_rows(line).saturating_sub(1));
        (first + above) as usize
    }

    /// The line `row` belongs to, and how many of its rows are above `row`
    /// (below the last row: the last line's last row).
    pub fn locate(&self, row: usize) -> (usize, usize) {
        let row = u32::try_from(row).unwrap_or(u32::MAX);
        let line = self.rows.line_of_row(row);
        let first = self.rows.line_first_row(line);
        let into = row
            .saturating_sub(first)
            .min(self.rows.line_rows(line).saturating_sub(1));
        (line, into as usize)
    }
}

/// A pane's layout of the lines two panes share, in rows: where each line's
/// rows start and how many it takes (none for a line it does not draw: a
/// line folded away, or one drawn as part of the block above it).
pub trait RowLayout {
    /// The rows of the whole text.
    fn total_rows(&self) -> u32;
    /// The line drawn on `row` (below the last row: the last line).
    fn line_of_row(&self, row: u32) -> usize;
    /// The first row of `line`.
    fn line_first_row(&self, line: usize) -> u32;
    /// The rows `line` takes.
    fn line_rows(&self, line: usize) -> u32;
}

/// A layout given as each line's rows, in order (the web client's: its
/// source rows, or its document's heights, per line).
pub struct LineRows {
    /// Where each line's rows start, and the total after the last.
    starts: Vec<u32>,
}

impl LineRows {
    pub fn new(rows: &[u32]) -> Self {
        let mut starts = Vec::with_capacity(rows.len() + 1);
        let mut at = 0u32;
        starts.push(0);
        for r in rows {
            at = at.saturating_add(*r);
            starts.push(at);
        }
        LineRows { starts }
    }
}

impl RowLayout for LineRows {
    fn total_rows(&self) -> u32 {
        *self.starts.last().unwrap_or(&0)
    }
    fn line_of_row(&self, row: u32) -> usize {
        // The last line whose rows start at or before `row` and that takes
        // any: the line drawn there.
        let lines = self.starts.len().saturating_sub(1);
        let after = self.starts[..lines].partition_point(|s| *s <= row);
        let mut line = after.saturating_sub(1);
        while line > 0 && self.line_rows(line) == 0 {
            line -= 1;
        }
        line
    }
    fn line_first_row(&self, line: usize) -> u32 {
        self.starts[line.min(self.starts.len() - 1)]
    }
    fn line_rows(&self, line: usize) -> u32 {
        let end = self.starts.len() - 1;
        if line >= end {
            return 0;
        }
        self.starts[line + 1] - self.starts[line]
    }
}

/// The row of `to` showing what row `row` of `from` shows: two layouts of the
/// same text, as two panes draw it.
///
/// Lines are where the two agree, so the row's line is found in `from` and its
/// place inside the line carried over in proportion: the third of five rows a
/// line takes in one pane is the row three fifths of the way through it in the
/// other. The lines `from` draws nothing for after it (a block's other lines,
/// a fold) go with it, so a block drawn as one in `from` is carried over to
/// all of its lines' rows in `to`. Proportion keeps the map monotonic — a
/// later row never maps to an earlier one — so the partner never scrolls back
/// while the driver goes on.
pub fn map_row(from: &impl RowLayout, to: &impl RowLayout, row: u32) -> u32 {
    let line = from.line_of_row(row);
    let first = from.line_first_row(line);
    let from_rows = from.line_rows(line).max(1);
    let next_row = first + from_rows;
    // The first row of what `to` draws after the line's span.
    let to_first = to.line_first_row(line);
    let to_end = if next_row >= from.total_rows() {
        to.total_rows()
    } else {
        to.line_first_row(from.line_of_row(next_row))
    };
    let to_rows = to_end.saturating_sub(to_first);
    let within = row.saturating_sub(first).min(from_rows - 1);
    to_first + ((within as u64 * to_rows as u64) / from_rows as u64) as u32
}

/// The screen row at which a same-text pair is lined up, for a driving pane
/// whose top row is `top`, scrolling at most to `max_top`, `height` rows tall.
///
/// Both panes show the same text, one of them taller (a rendered preview's
/// table frames and list spacing), so only one row of the window can show the
/// same line in both. Lining up the top row leaves everything below it drifting
/// apart by the whole window's difference; lining up the middle hides the top of
/// the document in the taller pane while the other shows line 1. So the aligned
/// row slides: row 0 while the document's top is in view, the middle of the
/// window through the body, the last row once its end is — each pane then shows
/// its own start and end, and the drift is split above and below the middle.
pub fn focus_row(top: u32, max_top: u32, height: u32) -> u32 {
    let last = height.saturating_sub(1);
    if max_top == 0 {
        return 0;
    }
    if max_top < last {
        // A document barely taller than the window: no room for the two ramps,
        // so slide evenly across it.
        return ((top.min(max_top) as u64 * last as u64) / max_top as u64) as u32;
    }
    let half = last / 2;
    let to_end = max_top.saturating_sub(top);
    if top < half {
        top
    } else if to_end < last - half {
        last - to_end
    } else {
        half
    }
}

/// The partner's top row for a driving pane whose top row is `top`.
///
/// `map` takes a driving-pane row to the partner row showing the same text.
/// The partner's top is chosen so the row [`focus_row`] picks shows the same
/// line in both panes, clamped to what the partner can scroll to. The two ends
/// are pinned: the top of one pane shows the top of the other, the end the end.
pub fn synced_top(
    top: u32,
    max_top: u32,
    height: u32,
    other_max_top: u32,
    map: impl Fn(u32) -> u32,
) -> u32 {
    if top == 0 {
        return 0;
    }
    if top >= max_top {
        return other_max_top;
    }
    let focus = focus_row(top, max_top, height);
    map(top + focus).saturating_sub(focus).min(other_max_top)
}

/// The driving pane's top row for which [`synced_top`] — the curve `curve` —
/// puts the partner at `other_top`: the inverse of that curve, for when the
/// partner is the one scrolled.
///
/// One curve relates the pair whichever pane is scrolled, so scrolling one and
/// then the other never jumps. The partner can stop between two of the curve's
/// values (it is taller, so it has rows the curve steps over); the driver then
/// takes the last top at or before it, and moving on in either pane carries on
/// along the curve in the same direction.
pub fn inverse_synced_top(other_top: u32, max_top: u32, curve: impl Fn(u32) -> u32) -> u32 {
    // The largest top whose partner is at or above `other_top`. The curve is
    // monotonic, so a binary search finds it.
    let (mut lo, mut hi) = (0u32, max_top);
    while lo < hi {
        let mid = lo + (hi - lo).div_ceil(2);
        if curve(mid) <= other_top {
            lo = mid;
        } else {
            hi = mid - 1;
        }
    }
    lo
}

/// A pane of a same-text pair: its top row, its height in rows, and the
/// furthest top it scrolls to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SyncPane {
    pub top: u32,
    pub height: u32,
    pub max_top: u32,
}

/// The partner's top row for a same-text pair: `left` and `right` the two
/// panes' layouts (the left one the source, which the curve is driven
/// from), `l` and `r` the panes, `left_leads` whether the left one leads
/// (the one the user moved). `previous` is the leader's top and the
/// partner's top the last sync left, when this leader led it too and has
/// moved since.
///
/// One curve ([`synced_top`]) relates the pair, driven from the left pane:
/// the right pane's top for each left top. Scrolling the right pane inverts
/// it, so the pair sits on the same curve whichever pane the user scrolls.
/// The partner never moves against the scroll: the leader went down, so the
/// partner does not go up, and the other way round. (The curve is monotonic,
/// but the aligned row slides with the window and a line laid out shorter in
/// the partner could still pull it back a row.)
pub fn partner_top(
    left: &impl RowLayout,
    right: &impl RowLayout,
    l: SyncPane,
    r: SyncPane,
    left_leads: bool,
    previous: Option<(u32, u32)>,
) -> u32 {
    let curve = |top: u32| {
        synced_top(top, l.max_top, l.height, r.max_top, |row| {
            map_row(left, right, row)
        })
    };
    let (d, p) = if left_leads { (l, r) } else { (r, l) };
    let mut target = if left_leads {
        curve(d.top)
    } else if d.top == 0 {
        0
    } else if d.top >= d.max_top {
        p.max_top
    } else {
        inverse_synced_top(d.top, p.max_top, curve)
    };
    if let Some((driver_top, partner_top)) = previous {
        if d.top > driver_top {
            target = target.max(partner_top.min(p.max_top));
        } else {
            target = target.min(partner_top);
        }
    }
    target
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_line_maps_from_the_anchor_above_and_holds_before_the_next() {
        // The left side has three lines (3..6) the right side lacks.
        let anchors = [(0, 0), (6, 3)];
        let map = |line| map_through_anchors(anchors.iter().copied(), line);
        assert_eq!(map(2), 2);
        // Inside the change: held at the right side's next anchor.
        assert_eq!(map(4), 3);
        assert_eq!(map(6), 3);
        assert_eq!(map(9), 6);
        // No anchors: line for line.
        assert_eq!(map_through_anchors(std::iter::empty(), 7), 7);
    }

    #[test]
    fn a_comparison_goes_row_for_row_through_its_fillers() {
        // The right side has three lines (3..6) the left lacks: the left
        // draws three filler rows below its line 2 for them. compare_files
        // anchors the line after the change on each side.
        let mut left_lines = vec![(1, 0); 10];
        left_lines[2] = (4, 0);
        let left = FlatLines::new(&left_lines);
        let right = FlatLines::new(&[(1, 0); 13]);
        assert_eq!(left.total_rows(), 13);
        assert_eq!(left.text_row(3), 6);
        let line_anchors = [(3usize, 6usize)];
        let rows = |this: &FlatLines, other: &FlatLines, flip: bool| {
            line_anchors
                .iter()
                .map(|&(l, r)| if flip { (r, l) } else { (l, r) })
                .map(|(a, o)| (this.text_row(a), other.text_row(o)))
                .collect::<Vec<_>>()
        };
        let (from_left, from_right) = (rows(&left, &right, false), rows(&right, &left, true));
        assert_eq!(from_left, vec![(6, 6)]);
        for top in 0..13 {
            // Either pane scrolled a row at a time: the other one row for row.
            let r = flat_partner_top(from_left.iter().copied(), top, right.total_rows());
            assert_eq!(r, top, "left top {top}");
            let l = flat_partner_top(from_right.iter().copied(), top, left.total_rows());
            assert_eq!(l, top, "right top {top}");
        }
        // The right's inserted lines at the top: the left's top inside its
        // fillers, the rows into line 2 counting them.
        assert_eq!(left.locate(2), (2, 0));
        assert_eq!(left.locate(3), (2, 1));
        assert_eq!(left.locate(5), (2, 3));
        assert_eq!(left.locate(6), (3, 0));
        // Below the last row: the last line's last row.
        assert_eq!(left.locate(40), (9, 0));

        // Fillers above the first line (a change at the very start): the
        // first line's text is drawn below them.
        let mut top_lines = vec![(1, 0); 4];
        top_lines[0] = (3, 2);
        let top_fill = FlatLines::new(&top_lines);
        assert_eq!(top_fill.text_row(0), 2);
        assert_eq!(top_fill.locate(1), (0, 1));
        assert_eq!(top_fill.text_row(9), top_fill.total_rows());
    }

    #[test]
    fn a_comparison_holds_at_the_change_without_fillers_and_ends_in_view() {
        // The left side has three lines (3..6) the right lacks and no
        // fillers yet (an edit waiting for its diff): the right holds at the
        // edge of the change until the left reaches the anchor after it.
        let left = FlatLines::new(&[(1, 0); 10]);
        let right = FlatLines::new(&[(1, 0); 7]);
        let anchors = [(left.text_row(6), right.text_row(3))];
        let map = |top| flat_partner_top(anchors.iter().copied(), top, right.total_rows());
        assert_eq!(map(2), 2);
        assert_eq!(map(4), 3);
        assert_eq!(map(6), 3);
        assert_eq!(map(8), 5);
        // Past the partner's end: its last row, still in view.
        assert_eq!(map(9), 6);
        assert_eq!(flat_partner_top(std::iter::empty(), 30, 7), 6);
    }

    #[test]
    fn focus_row_slides_from_the_top_through_the_middle_to_the_end() {
        // 100 rows to scroll through in a 21-row window: the ramps are 10 rows.
        assert_eq!(focus_row(0, 100, 21), 0);
        assert_eq!(focus_row(4, 100, 21), 4);
        assert_eq!(focus_row(10, 100, 21), 10);
        assert_eq!(focus_row(50, 100, 21), 10);
        assert_eq!(focus_row(90, 100, 21), 10);
        assert_eq!(focus_row(95, 100, 21), 15);
        assert_eq!(focus_row(100, 100, 21), 20);
        // Every step moves the aligned row by at most one, never back.
        for top in 0..100 {
            let (a, b) = (focus_row(top, 100, 21), focus_row(top + 1, 100, 21));
            assert!(b == a || b == a + 1, "top {top}: {a} -> {b}");
        }
        // Too short for both ramps: an even slide, still end to end.
        assert_eq!(focus_row(0, 5, 21), 0);
        assert_eq!(focus_row(5, 5, 21), 20);
        assert_eq!(focus_row(0, 0, 21), 0);
    }

    #[test]
    fn synced_top_pins_the_ends_and_never_steps_back() {
        // A partner twice as tall: row r shows what row r/2 shows here.
        let double = |r: u32| r * 2;
        let (max_top, height, other_max) = (80, 21, 180);
        assert_eq!(synced_top(0, max_top, height, other_max, double), 0);
        assert_eq!(
            synced_top(max_top, max_top, height, other_max, double),
            other_max
        );
        let mut last = 0;
        for top in 1..=max_top {
            let t = synced_top(top, max_top, height, other_max, double);
            assert!(t >= last, "top {top}: partner went back from {last} to {t}");
            last = t;
        }
        // In the body the middle row lines up: row 50+10 here is row 120 there,
        // which the partner shows 10 rows down.
        assert_eq!(synced_top(50, max_top, height, other_max, double), 110);
    }

    #[test]
    fn inverse_synced_top_undoes_the_curve() {
        let (max_top, height, other_max) = (80, 21, 180);
        let curve = |top: u32| synced_top(top, max_top, height, other_max, |r| r * 2);
        for top in 0..=max_top {
            assert_eq!(inverse_synced_top(curve(top), max_top, curve), top);
        }
        // Between two of the curve's values: the earlier top.
        let (a, b) = (curve(40), curve(41));
        assert!(b > a + 1);
        assert_eq!(inverse_synced_top(a + 1, max_top, curve), 40);
        assert_eq!(inverse_synced_top(other_max, max_top, curve), max_top);
    }

    #[test]
    fn a_row_maps_into_its_line_in_proportion_and_a_block_spans_its_lines() {
        // Line 1 wraps onto 4 rows on the left and takes 2 on the right.
        let left = LineRows::new(&[1, 4, 1]);
        let right = LineRows::new(&[1, 2, 1]);
        assert_eq!(left.total_rows(), 6);
        assert_eq!(left.line_of_row(3), 1);
        assert_eq!(map_row(&left, &right, 0), 0);
        assert_eq!(map_row(&left, &right, 1), 1);
        assert_eq!(map_row(&left, &right, 3), 2);
        assert_eq!(map_row(&left, &right, 5), 3);
        // Lines 0 and 1 drawn as one block of 6 rows (the second line takes
        // none of its own): its rows carried over to both lines' rows.
        let doc = LineRows::new(&[6, 0, 2]);
        let source = LineRows::new(&[1, 2, 2]);
        assert_eq!(doc.line_of_row(4), 0);
        assert_eq!(map_row(&doc, &source, 0), 0);
        assert_eq!(map_row(&doc, &source, 3), 1);
        assert_eq!(map_row(&doc, &source, 5), 2);
        assert_eq!(map_row(&doc, &source, 6), 3);
        // Monotonic both ways.
        for (a, b) in [(&doc, &source), (&source, &doc)] {
            let mut last = 0;
            for row in 0..a.total_rows() {
                let m = map_row(a, b, row);
                assert!(m >= last, "row {row}: {last} -> {m}");
                last = m;
            }
        }
    }

    #[test]
    fn the_partner_follows_either_pane_on_one_curve_and_never_against_the_scroll() {
        // A source of 100 one-row lines beside a document where every line
        // takes two rows; both panes 21 rows tall.
        let source = LineRows::new(&[1; 100]);
        let doc = LineRows::new(&[2; 100]);
        let pane = |top: u32, total: u32| SyncPane {
            top,
            height: 21,
            max_top: total - 21,
        };
        // The source leads: the middle row lines up in the body.
        let t = partner_top(&source, &doc, pane(50, 100), pane(0, 200), true, None);
        assert_eq!(t, 110);
        // The document leads from there: the source goes back where it was.
        let back = partner_top(&source, &doc, pane(0, 100), pane(110, 200), false, None);
        assert_eq!(back, 50);
        // The ends are pinned.
        assert_eq!(
            partner_top(&source, &doc, pane(79, 100), pane(0, 200), true, None),
            179
        );
        assert_eq!(
            partner_top(&source, &doc, pane(0, 100), pane(0, 200), true, None),
            0
        );
        // Scrolled down, the partner does not go up from where it was.
        let held = partner_top(
            &source,
            &doc,
            pane(51, 100),
            pane(0, 200),
            true,
            Some((50, 150)),
        );
        assert_eq!(held, 150);
    }
}
