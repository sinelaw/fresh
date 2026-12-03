//! How two panes scrolled together map a line of one to the other, through
//! the anchors that pair their lines: the editor's scroll-sync groups
//! (`createScrollSyncGroup` / `setScrollSyncAnchors`), and the web client's
//! (through its WebAssembly module), from this one function.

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

#[cfg(test)]
mod tests {
    use super::map_through_anchors;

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
}
