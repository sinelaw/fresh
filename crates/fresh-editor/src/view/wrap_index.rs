//! Byte ↔ visual row: the coordinate service.
//!
//! Replaces the deleted `VisualRowIndex` and the row-count
//! side of the wrap caches. Two things make it different from what it replaces,
//! and both are the point:
//!
//! 1. **It is not keyed on the buffer version.** Every cache in this area folds
//!    `buffer.version()` into its key, so an edit invalidates it and the next
//!    frame rebuilds from scratch — which is why a 500 KB single-line file
//!    re-wraps entirely on each keystroke despite two caches sitting right
//!    there. This structure is *repaired* by [`WrapIndex::damage_bytes`]: an
//!    edit at byte N leaves every row boundary before N's row untouched, and
//!    rewrapping forward from there resynchronises within a row or two.
//!
//! 2. **Totals are a Fenwick tree**, not a prefix-sum array — a flat array makes
//!    every edit O(lines) just to re-shift the sums.
//!
//! Byte↔line is deliberately *not* stored here: the buffer's own line index
//! already answers it and already shifts on edit, and duplicating it would mean
//! two structures to keep repaired.
//!
//! The index is **canonical** — built with no cursors, so cursor movement never
//! damages it. Cursor-aware layout exists only inside the renderer's window.

use crate::model::buffer::{Buffer, LineEnding};
use crate::view::line_wrap_cache::CacheViewMode;
use crate::view::soft_break::SoftBreakRender;
use crate::view::ui::split_rendering::base_tokens::build_line_tokens_from;
use crate::view::wrap_machine::{RowCarry, RowInfo, WrapMachine, WrapOutput, WrapRule};
use fresh_core::api::{ViewTokenWire, ViewTokenWireKind};

/// Everything that changes where rows break, other than the text itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WrapIndexGeometry {
    pub rule: WrapRule,
    pub view_mode: CacheViewMode,
    /// Hash of the collapsed fold ranges, or 0 when nothing is folded.
    ///
    /// Folds live on the split, not the buffer — two panes on one file can fold
    /// differently — so they are part of the *view* half of the key, next to
    /// the rule and the view mode, rather than the buffer-global decorations.
    ///
    /// They are in the key at all because a collapsed line occupies no visual
    /// row, and a coordinate system that counts rows nobody can scroll to gives
    /// the scrollbar phantom rows and makes the wheel move a different distance
    /// than it reports. Keeping folds out instead means every consumer applies
    /// its own correction, which is what `folds.is_empty()` was standing in for
    /// — the render path did not correct for folds, it declined to run.
    pub fold_signature: u64,
}

/// Hash the collapsed ranges into a [`WrapIndexGeometry::fold_signature`].
pub fn fold_signature(folds: &[std::ops::Range<usize>]) -> u64 {
    use std::hash::{Hash, Hasher};
    if folds.is_empty() {
        return 0;
    }
    let mut h = std::collections::hash_map::DefaultHasher::new();
    for r in folds {
        r.start.hash(&mut h);
        r.end.hash(&mut h);
    }
    // 0 means "nothing folded"; a real fold set must never collide with it.
    h.finish() | 1
}

/// One line's decorations: its soft breaks, its conceals (the byte range and
/// what replaces it), and its inline hints.
type LineDecorations<'a> = (
    Vec<SoftBreakRender>,
    Vec<(std::ops::Range<usize>, Option<&'a str>)>,
    Vec<crate::view::ui::split_rendering::transforms::InlineHint>,
);

/// Plugin decorations that move row boundaries, snapshotted for one build.
///
/// Owned data rather than a borrow of the managers, because the build holds
/// `&mut Buffer` and a `&EditorState` alongside it does not borrow. Resolve it
/// with [`crate::state::EditorState::index_decorations`] before the build.
///
/// Cursor-blind by construction: every query is made with an empty cursor list.
/// That is the index's defining convention, not an approximation — scroll
/// position must not change because a cursor moved, which is also why
/// `pipeline_inputs_version` leaves cursor position out. Cursor-dependent
/// activation belongs to the renderer's window, where it is cheap and local.
#[derive(Debug, Clone, Default)]
pub struct IndexDecorations {
    /// Sorted by position. Carries each break's continuation prefix as well
    /// as its indent so the index builds the *same* token stream the
    /// renderer does; the prefix's style is unresolved here (the index
    /// measures and never draws).
    pub soft_breaks: Vec<SoftBreakRender>,
    /// Sorted by start; `None` replacement means "hide", `Some` means "replace".
    pub conceals: Vec<(std::ops::Range<usize>, Option<String>)>,
    /// Inline hints, styleless — the index measures and never draws.
    pub inline_hints: Vec<crate::view::ui::split_rendering::transforms::InlineHint>,
    /// Collapsed byte ranges, sorted by start. Per split, unlike the rest —
    /// see [`WrapIndexGeometry::fold_signature`], which keys the index on them.
    pub folds: Vec<std::ops::Range<usize>>,
    /// Sorted anchor bytes of plugin virtual *lines* (whole extra rows, e.g.
    /// markdown_compose's table borders). Part of the snapshot so the index
    /// derives per-line virtual row counts itself — callers used to pass a
    /// closure over a side list, which left the snapshot incomplete and the
    /// virtual half undiffable.
    pub virtual_lines: Vec<usize>,
    /// The anchors in `virtual_lines` of lines drawn *above* their line (a
    /// table row's `├─┼─┤`), sorted. The rest are drawn below it (a list
    /// item's spacer), and the index orders a line's rows the way they are
    /// drawn: rows above, the text, rows below.
    pub virtual_lines_above: Vec<usize>,
}

impl IndexDecorations {
    pub fn is_empty(&self) -> bool {
        self.soft_breaks.is_empty()
            && self.conceals.is_empty()
            && self.inline_hints.is_empty()
            && self.folds.is_empty()
            && self.virtual_lines.is_empty()
    }

    /// Virtual lines anchored in `start..end`.
    pub fn virtual_rows_in(&self, start: usize, end: usize) -> u32 {
        let lo = self.virtual_lines.partition_point(|p| *p < start);
        let hi = self.virtual_lines.partition_point(|p| *p < end);
        (hi - lo) as u32
    }

    /// Virtual lines anchored in `start..end` that are drawn above their line.
    pub fn virtual_rows_above_in(&self, start: usize, end: usize) -> u32 {
        let lo = self.virtual_lines_above.partition_point(|p| *p < start);
        let hi = self.virtual_lines_above.partition_point(|p| *p < end);
        (hi - lo) as u32
    }

    /// Move every stored position the way the buffer's markers moved for this
    /// edit, so the snapshot stays in current buffer coordinates.
    ///
    /// This mirrors `MarkerList`, and has to agree with it exactly: the repair
    /// paths lay lines out against this snapshot, and a position that drifts
    /// from its marker makes the index describe a line the renderer never
    /// draws. Two rules, matching `IntervalTree::adjust_recursive`:
    ///
    /// * **Deletion** collapses the removed span onto its start — a position
    ///   inside it clamps to `start`, one after it moves back by `removed`.
    /// * **Insertion** is *right gravity* by default: a position sitting
    ///   exactly at the insertion point is pushed forward. That is what
    ///   `MarkerList::create` does, and what every decoration anchor here is,
    ///   with one exception: an inline hint carries its own
    ///   [`MarkerGravity`](crate::view::virtual_text::MarkerGravity), because
    ///   inlay hints ask for left-gravity markers so an edit at a hint's
    ///   anchor cannot drag the hint off its line (issue #722). A left-gravity
    ///   anchor stays where it is when text is inserted exactly at it. (This
    ///   rule used to take a `left_affinity` flag that never reached the tree,
    ///   and call sites labelled their markers by that flag rather than by
    ///   what the tree did — which is how this was written backwards in the
    ///   first place. The flag is gone; `create_left_gravity` is the real
    ///   thing, and gravity now travels with the decoration.)
    ///
    /// Getting the insertion rule backwards is not a boundary nicety: typing
    /// one character immediately before a conceal left the snapshot's copy of
    /// it a full insertion-length behind the live one, so the index believed
    /// the line had fewer visible columns than the renderer drew. Nothing
    /// detected it either, because an insertion bumps no decoration version,
    /// so `ensure_built` short-circuits and never reaches the diff. Sources
    /// that re-publish per edit (markdown_compose) healed a frame later;
    /// sources that do not (LSP inlay hints) stayed wrong indefinitely.
    ///
    /// The composed map is monotone, so all five lists stay sorted.
    pub fn shift_for_edit(&mut self, start: usize, removed: usize, inserted: usize) {
        if removed == 0 && inserted == 0 {
            return;
        }
        let end_old = start + removed;
        let shift = |p: usize| -> usize {
            // Production applies the halves as separate marker adjustments
            // (`apply_delete`, then `apply_insert`); a replace is their
            // composition, so compose them here in the same order.
            let p = if p <= start {
                p
            } else if p < end_old {
                start
            } else {
                p - removed
            };
            if p >= start {
                p + inserted
            } else {
                p
            }
        };
        for b in &mut self.soft_breaks {
            b.position = shift(b.position);
        }
        for p in &mut self.virtual_lines {
            *p = shift(*p);
        }
        for p in &mut self.virtual_lines_above {
            *p = shift(*p);
        }
        for h in &mut self.inline_hints {
            // A left-gravity hint anchored exactly at the insertion point
            // stays put, matching what the marker tree does to the live
            // anchor; everything else follows the default right-gravity
            // rule above.
            h.anchor = if h.gravity == crate::view::virtual_text::MarkerGravity::Left
                && removed == 0
                && h.anchor == start
            {
                h.anchor
            } else {
                shift(h.anchor)
            };
        }
        for (r, _) in &mut self.conceals {
            let s = shift(r.start);
            *r = s..shift(r.end).max(s);
        }
        for r in &mut self.folds {
            let s = shift(r.start);
            *r = s..shift(r.end).max(s);
        }
    }

    /// Byte ranges where `self` and `new` disagree, coalesced and sorted — the
    /// exact damage a decoration change did, computed with no help from the
    /// managers. Every entry present in one snapshot but not the other (moved
    /// entries count as removed + added) contributes its range; a line whose
    /// decorations appear in neither diff side wraps identically under both
    /// snapshots, which is what makes repairing only these ranges sound.
    fn changed_ranges(&self, new: &IndexDecorations) -> Vec<std::ops::Range<usize>> {
        let mut ranges: Vec<std::ops::Range<usize>> = Vec::new();

        diff_sorted(
            &self.soft_breaks,
            &new.soft_breaks,
            |a| a.position,
            |a, b| a == b,
            &mut |e: &SoftBreakRender| ranges.push(e.position..e.position + 1),
        );
        diff_sorted(
            &self.conceals,
            &new.conceals,
            |a| a.0.start,
            |a, b| a == b,
            &mut |e: &(std::ops::Range<usize>, Option<String>)| {
                ranges.push(e.0.start..e.0.end.max(e.0.start + 1))
            },
        );
        // Layout-relevant hint equality: anchor, text, and placement decide
        // where rows break; style is draw-only (and `None` on index paths).
        diff_sorted(
            &self.inline_hints,
            &new.inline_hints,
            |h| h.anchor,
            |a, b| a.anchor == b.anchor && a.text == b.text && a.position == b.position,
            &mut |h: &crate::view::ui::split_rendering::transforms::InlineHint| {
                ranges.push(h.anchor..h.anchor + 1)
            },
        );
        diff_sorted(
            &self.virtual_lines,
            &new.virtual_lines,
            |p| *p,
            |a, b| a == b,
            &mut |p: &usize| ranges.push(*p..*p + 1),
        );
        // A line moving from below its anchor to above it keeps its anchor,
        // so the side is diffed on its own.
        diff_sorted(
            &self.virtual_lines_above,
            &new.virtual_lines_above,
            |p| *p,
            |a, b| a == b,
            &mut |p: &usize| ranges.push(*p..*p + 1),
        );
        // Folds are part of the geometry key, so two snapshots under one
        // geometry normally agree and this arm finds nothing. It is not a
        // backstop against a `fold_signature` collision — folds are not in
        // `PipelineInputs`, so a fold-only change with a colliding signature
        // never reaches the diff at all. It earns its place for the case where
        // some other manager's version moves in the same frame as a fold
        // change, where it keeps the two snapshots from disagreeing silently.
        diff_sorted(
            &self.folds,
            &new.folds,
            |r| r.start,
            |a, b| a == b,
            &mut |r: &std::ops::Range<usize>| ranges.push(r.start..r.end.max(r.start + 1)),
        );

        ranges.sort_by_key(|r| r.start);
        let mut merged: Vec<std::ops::Range<usize>> = Vec::with_capacity(ranges.len());
        for r in ranges {
            match merged.last_mut() {
                Some(last) if r.start <= last.end => last.end = last.end.max(r.end),
                _ => merged.push(r),
            }
        }
        merged
    }

    /// Whether a conceal hides the line break at byte `newline`, drawing the
    /// line after it as a continuation of the line it ends — compose's
    /// paragraph join. Conceals are sorted by start; one starting more than
    /// [`JOIN_LOOKBACK`] bytes before the break is not looked for.
    fn hides_line_break(&self, newline: usize) -> bool {
        let i = self.conceals.partition_point(|(r, _)| r.start <= newline);
        self.conceals[..i]
            .iter()
            .rev()
            .take_while(|(r, _)| r.start.saturating_add(JOIN_LOOKBACK) >= newline)
            .any(|(r, _)| r.end > newline)
    }

    /// Is every byte of `line_start..line_end` inside a collapsed range?
    ///
    /// A fold's header line only *partly* overlaps its range — its own text is
    /// still drawn with the folded tail skipped — so it is not hidden. The lines
    /// after it are, and those are the ones that must stop occupying rows.
    fn line_is_hidden(&self, line_start: usize, line_end: usize) -> bool {
        if self.folds.is_empty() {
            return false;
        }
        if line_start >= line_end {
            return self.folds.iter().any(|r| r.contains(&line_start));
        }
        self.folds
            .iter()
            .any(|r| r.start <= line_start && line_end <= r.end)
    }

    /// The decorations touching `line_start..line_end`, as the transforms want
    /// them. Conceals are kept whenever they *overlap* the line rather than
    /// start inside it: one spanning a line break still hides part of this line.
    fn for_line(&self, line_start: usize, line_end: usize) -> LineDecorations<'_> {
        let breaks = self
            .soft_breaks
            .iter()
            .filter(|b| b.position >= line_start && b.position < line_end)
            .cloned()
            .collect();
        let conceals = self
            .conceals
            .iter()
            .filter(|(r, _)| r.start < line_end && r.end > line_start)
            .map(|(r, t)| (r.clone(), t.as_deref()))
            .collect();
        let hints = self
            .inline_hints
            .iter()
            .filter(|h| h.anchor >= line_start && h.anchor < line_end)
            .cloned()
            .collect();
        (breaks, conceals, hints)
    }
}

/// Two-pointer symmetric difference over position-sorted slices.
///
/// Items whose sort keys differ belong to one side only; items at the same
/// key are compared with `eq` (equal → common, skipped; different → both are
/// damage). Ties on the key are resolved conservatively — a run of same-key
/// entries that differs in any way reports the whole run — which only ever
/// *over*-reports damage, never under.
fn diff_sorted<T>(
    old: &[T],
    new: &[T],
    key: impl Fn(&T) -> usize,
    eq: impl Fn(&T, &T) -> bool,
    damaged: &mut impl FnMut(&T),
) {
    let (mut i, mut j) = (0, 0);
    while i < old.len() && j < new.len() {
        let (a, b) = (&old[i], &new[j]);
        match key(a).cmp(&key(b)) {
            std::cmp::Ordering::Less => {
                damaged(a);
                i += 1;
            }
            std::cmp::Ordering::Greater => {
                damaged(b);
                j += 1;
            }
            std::cmp::Ordering::Equal => {
                if !eq(a, b) {
                    damaged(a);
                    damaged(b);
                }
                i += 1;
                j += 1;
            }
        }
    }
    for a in &old[i..] {
        damaged(a);
    }
    for b in &new[j..] {
        damaged(b);
    }
}

/// Row structure of one logical line.
#[derive(Debug, Clone)]
pub struct LineWrap {
    /// Line-relative byte offset of each visual row's start. Begins at 0,
    /// except for a line drawn as the continuation of the line above (see
    /// [`joined_run`]): its first part sits on that line's last row, so its
    /// rows are the ones that *start* inside it — possibly none at all.
    pub row_starts: Vec<u32>,
    /// State to resume each row with — what makes mid-line rendering and
    /// incremental repair possible.
    pub carries: Vec<RowCarry>,
    /// Whether each row can be resumed at by byte alone.
    ///
    /// False when the row opens with injected content the carry cannot
    /// reconstruct: a soft break's newline, an inline hint that wrapped onto
    /// this row, a conceal's replacement text. Whether such content sits on this
    /// row or the previous one is a decision the wrap made, and a byte offset
    /// does not record it. A hanging indent *is* reconstructible — it is in the
    /// carry — so indented continuations stay resumable.
    pub resumable: Vec<bool>,
    /// Plugin virtual lines anchored in this logical line.
    pub virtual_rows: u32,
    /// How many of `virtual_rows` are drawn above the line's text; the rest
    /// are drawn below it. Rows are ordered as drawn.
    pub virtual_above: u32,
    /// Every byte of this line is inside a collapsed fold, so it draws nothing
    /// and occupies no visual row.
    pub hidden: bool,
}

impl Default for LineWrap {
    fn default() -> Self {
        Self {
            row_starts: vec![0],
            carries: vec![RowCarry::default()],
            resumable: vec![true],
            virtual_rows: 0,
            virtual_above: 0,
            hidden: false,
        }
    }
}

impl LineWrap {
    pub fn wrap_rows(&self) -> u32 {
        self.row_starts.len() as u32
    }

    pub fn total_rows(&self) -> u32 {
        if self.hidden {
            return 0;
        }
        self.wrap_rows() + self.virtual_rows
    }
}

/// Where a visual row lives.
#[derive(Debug, Clone, Copy)]
pub struct RowAddr {
    pub row: u32,
    pub byte: usize,
    pub line: usize,
    /// Drawn rows between the line's first row and this one — what
    /// `Viewport::top_view_line_offset` means, and every consumer stores it
    /// there.
    ///
    /// Counts the line's virtual rows, so `line_first_row(line) + row_in_line`
    /// reconstructs `row` exactly. Using the wrap-segment index here instead
    /// silently drops `virtual_rows`, and the reconstruction lands that many
    /// rows above where it started — a round trip that loses rows every time
    /// the viewport is re-derived from the pair.
    pub row_in_line: usize,
    pub carry: RowCarry,
    pub is_virtual: bool,
}

/// Point-update / prefix-query over per-line row counts.
#[derive(Debug, Default, Clone)]
pub struct Fenwick {
    n: usize,
    tree: Vec<i64>,
}

impl Fenwick {
    pub fn rebuild(&mut self, values: &[u32]) {
        self.n = values.len();
        self.tree = vec![0; self.n + 1];
        for (i, &v) in values.iter().enumerate() {
            self.add(i, v as i64);
        }
    }

    fn add(&mut self, i: usize, delta: i64) {
        let mut i = i + 1;
        while i <= self.n {
            self.tree[i] += delta;
            i += i & i.wrapping_neg();
        }
    }

    /// Replace entry `i`'s value.
    ///
    /// `i` is always a line the caller has already indexed in `lines`, and the
    /// tree is rebuilt from `lines` whenever that vector's length changes, so
    /// an out-of-range index means the two have drifted apart — which would
    /// otherwise show up only as quietly wrong row totals, forever.
    pub fn set(&mut self, i: usize, old: u32, new: u32) {
        debug_assert!(i < self.n, "Fenwick index {i} out of range for {}", self.n);
        if old != new && i < self.n {
            self.add(i, new as i64 - old as i64);
        }
    }

    /// Sum of entries `[0, i)`.
    pub fn prefix(&self, i: usize) -> u32 {
        let mut i = i.min(self.n);
        let mut total: i64 = 0;
        while i > 0 {
            total += self.tree[i];
            i -= i & i.wrapping_neg();
        }
        total.max(0) as u32
    }

    pub fn total(&self) -> u32 {
        self.prefix(self.n)
    }

    /// Largest index whose prefix sum is `<= row` — the line owning that row.
    pub fn find(&self, row: u32) -> usize {
        let mut idx = 0usize;
        let mut bit = 1usize;
        while bit * 2 <= self.n {
            bit *= 2;
        }
        let mut remaining = row as i64;
        while bit > 0 {
            let next = idx + bit;
            if next <= self.n && self.tree[next] <= remaining {
                idx = next;
                remaining -= self.tree[next];
            }
            bit /= 2;
        }
        idx
    }
}

/// One buffer's row boundaries under one geometry.
#[derive(Debug, Default)]
pub struct WrapIndex {
    geometry: Option<WrapIndexGeometry>,
    lines: Vec<LineWrap>,
    rows: Fenwick,
    built: bool,
    /// Versions of the pipeline inputs the current build reflects, kept
    /// per-component so staleness has a *shape*: a buffer mismatch is repaired
    /// by [`WrapIndex::damage_bytes`], a decoration mismatch by diffing the
    /// stored snapshot against the fresh one (see [`WrapIndex::ensure_built`]).
    inputs: crate::view::line_wrap_cache::PipelineInputs,
    /// The decorations this build reflects, in **current buffer coordinates**:
    /// repairs rebuild lines against it, and `damage_bytes` shifts its
    /// positions the way the live markers shifted, so it never goes stale
    /// across text edits. Content changes arrive by diff — `ensure_built`
    /// compares it against the freshly resolved snapshot and repairs exactly
    /// the lines where they disagree.
    decorations: IndexDecorations,
    stats: WrapIndexStats,
}

/// How much building this index has done, and through which channel.
///
/// A full rebuild is O(buffer) — it lays out every logical line — so
/// `lines_built` divided by the buffer's line count is how many times the
/// whole document has been re-laid-out; one is the design. Everything
/// incremental lands in `lines_repaired`, counted at the point a line is
/// actually re-laid-out, so it covers *both* repair channels: decoration
/// diffs and text edits. Counting only the decoration side would leave a
/// regression that made every keystroke repair a wide span invisible to the
/// tests that use these numbers as their cost oracle.
///
/// `decoration_repairs` counts diffs that found real work; a version bump
/// whose snapshot turned out identical is free and is not counted, so the
/// number means "batches that changed something", not "batches seen".
///
/// `repair_bytes_read` counts the source bytes text-edit repairs tokenised.
/// A repair that reads from its resume row to the line's end pays for the
/// whole tail, which on a long line is the O(line) cost the windowed read
/// exists to avoid; one that resyncs inside its windows pays for a few rows.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct WrapIndexStats {
    pub rebuilds: u64,
    pub lines_built: u64,
    pub decoration_repairs: u64,
    pub lines_repaired: u64,
    pub repair_bytes_read: u64,
}

impl WrapIndexStats {
    fn merge(self, other: WrapIndexStats) -> WrapIndexStats {
        WrapIndexStats {
            rebuilds: self.rebuilds + other.rebuilds,
            lines_built: self.lines_built + other.lines_built,
            decoration_repairs: self.decoration_repairs + other.decoration_repairs,
            lines_repaired: self.lines_repaired + other.lines_repaired,
            repair_bytes_read: self.repair_bytes_read + other.repair_bytes_read,
        }
    }
}

impl WrapIndex {
    pub fn is_built_for(
        &self,
        geometry: &WrapIndexGeometry,
        inputs: crate::view::line_wrap_cache::PipelineInputs,
    ) -> bool {
        self.built && self.geometry.as_ref() == Some(geometry) && self.inputs == inputs
    }

    pub fn lines(&self) -> &[LineWrap] {
        &self.lines
    }

    /// Build work this index has done. See [`WrapIndexStats`].
    pub fn stats(&self) -> WrapIndexStats {
        self.stats
    }

    /// Make the index current for `geometry`, choosing the cheapest sufficient
    /// path:
    ///
    /// * everything matches — free;
    /// * only the decoration versions moved — diff the stored snapshot against
    ///   `decorations` and rebuild exactly the disagreeing lines. This is what
    ///   keeps a first scroll through a plugin-decorated file O(viewport) per
    ///   frame: each `lines_changed` batch damages only the lines it decorated,
    ///   while the rebuild-per-frame it replaced cost O(buffer) per frame;
    /// * the buffer version or geometry moved — full rebuild, the one
    ///   O(buffer) operation in the design. (Buffer edits normally arrive via
    ///   [`WrapIndex::damage_bytes`] and never reach this case; hitting it
    ///   means the index was cold or the buffer was replaced wholesale.)
    pub fn ensure_built(
        &mut self,
        buffer: &mut Buffer,
        geometry: WrapIndexGeometry,
        inputs: crate::view::line_wrap_cache::PipelineInputs,
        line_ending: LineEnding,
        decorations: &IndexDecorations,
    ) {
        if self.is_built_for(&geometry, inputs) {
            return;
        }
        if self.built
            && self.geometry.as_ref() == Some(&geometry)
            && self.inputs.buffer == inputs.buffer
            && self.repair_decorations(buffer, inputs, line_ending, decorations)
        {
            return;
        }
        self.rebuild_full(buffer, geometry, inputs, line_ending, decorations);
    }

    fn rebuild_full(
        &mut self,
        buffer: &mut Buffer,
        geometry: WrapIndexGeometry,
        inputs: crate::view::line_wrap_cache::PipelineInputs,
        line_ending: LineEnding,
        decorations: &IndexDecorations,
    ) {
        let line_count = buffer.line_count().unwrap_or(1).max(1);
        let mut lines = Vec::with_capacity(line_count);
        for line in 0..line_count {
            if line < lines.len() {
                // Built with the run it belongs to.
                continue;
            }
            let (first, last) = joined_run(buffer, line, decorations);
            if last > first {
                lines.extend(build_run(
                    buffer,
                    first,
                    last,
                    geometry.rule,
                    line_ending,
                    decorations,
                ));
                continue;
            }
            let vrows = line_virtual_rows(buffer, line, decorations);
            if let Some(flat) = try_build_line_flat(buffer, line, geometry.rule, vrows, decorations)
            {
                lines.push(flat);
                continue;
            }
            lines.push(build_line(
                buffer,
                line,
                geometry.rule,
                line_ending,
                vrows,
                decorations,
            ));
        }
        self.stats.rebuilds += 1;
        self.stats.lines_built += line_count as u64;
        let counts: Vec<u32> = lines.iter().map(|l| l.total_rows()).collect();
        self.rows.rebuild(&counts);
        self.lines = lines;
        self.geometry = Some(geometry);
        self.inputs = inputs;
        self.decorations = decorations.clone();
        self.built = true;
    }

    /// Adopt a decoration change by rebuilding only the lines where the stored
    /// snapshot and `decorations` disagree. Returns `false` when a rebuild is
    /// the better tool — the damage covers most of the buffer, or the line
    /// count disagrees (a text edit that bypassed `damage_bytes`).
    ///
    /// Sound because both snapshots are in current buffer coordinates
    /// (`damage_bytes` keeps the stored one shifted), so a line outside every
    /// diff range sees byte-identical decorations under either snapshot and
    /// its layout cannot differ. Decorations never change the *logical* line
    /// structure — that is buffer text — so lines are rebuilt in place and no
    /// splice is needed.
    fn repair_decorations(
        &mut self,
        buffer: &mut Buffer,
        inputs: crate::view::line_wrap_cache::PipelineInputs,
        line_ending: LineEnding,
        decorations: &IndexDecorations,
    ) -> bool {
        let line_count = buffer.line_count().unwrap_or(1).max(1);
        if line_count != self.lines.len() {
            return false;
        }
        let last_line = line_count - 1;
        // Merge the byte ranges into line spans before deciding anything:
        // ranges are many and small (one per changed decoration), lines are
        // what repair pays for.
        let mut spans: Vec<(usize, usize)> = Vec::new();
        for range in self.decorations.changed_ranges(decorations) {
            // Both ends clamp to a real line: `get_line_number` falls back to
            // byte arithmetic when the buffer carries no line metadata, and an
            // unclamped `first` there could exceed `last` and underflow the
            // width below.
            let first = buffer
                .get_line_number(range.start.min(buffer.len()))
                .min(last_line);
            let last = buffer
                .get_line_number(range.end.min(buffer.len()))
                .min(last_line);
            match spans.last_mut() {
                Some((_, prev_last)) if first <= *prev_last + 1 => {
                    *prev_last = (*prev_last).max(last)
                }
                _ => spans.push((first, last)),
            }
        }
        let damaged: usize = spans.iter().map(|(f, l)| l - f + 1).sum();
        if damaged > line_count / 2 {
            return false;
        }
        if spans.is_empty() {
            // The versions moved but the decorations did not — plugins
            // republish identical state constantly. Adopting the versions is
            // the whole job; an empty diff means the snapshots are equal, so
            // there is nothing to copy and no layout work to report.
            self.inputs = inputs;
            return true;
        }

        // A change can join lines or split a run (a virtual line added
        // between two joined lines breaks them apart): repair each span out
        // to the runs it touches under the old snapshot as well as the new,
        // or the half of a run the change didn't touch keeps its old layout.
        let spans: Vec<(usize, usize)> = spans
            .into_iter()
            .map(|(first, last)| {
                let old = (
                    joined_run(buffer, first, &self.decorations).0,
                    joined_run(buffer, last, &self.decorations).1,
                );
                let new = (
                    joined_run(buffer, first, decorations).0,
                    joined_run(buffer, last, decorations).1,
                );
                (old.0.min(new.0), old.1.max(new.1).min(last_line))
            })
            .collect();
        // The new snapshot must be in place before any line is rebuilt —
        // `rebuild_one` reads `self.decorations`.
        self.decorations = decorations.clone();
        let geometry = self.geometry.expect("repair_decorations requires a build");
        for (first, last) in spans {
            let mut line = first;
            while line <= last {
                // Each `rebuild_one` reports its own lines, so
                // `lines_repaired` needs no separate accounting here; a run
                // is rebuilt once, for all of its lines.
                line = self.rebuild_one(buffer, line, geometry.rule, line_ending) + 1;
            }
        }
        self.inputs = inputs;
        self.stats.decoration_repairs += 1;
        true
    }

    // -- queries -------------------------------------------------------------

    pub fn total_rows(&self) -> u32 {
        self.rows.total().max(1)
    }

    /// Absolute row index of `line`'s first row.
    /// One line's canonical wrap structure, for the render path's
    /// cursor-line expansion.
    pub fn line_wrap(&self, line: usize) -> Option<&LineWrap> {
        self.lines.get(line)
    }

    pub fn line_first_row(&self, line: usize) -> u32 {
        self.rows.prefix(line)
    }

    /// Absolute visual row containing `byte`. O(log lines + log rows).
    pub fn row_of_byte(&self, buffer: &Buffer, byte: usize) -> u32 {
        if self.lines.is_empty() {
            return 0;
        }
        let line = buffer.get_line_number(byte).min(self.lines.len() - 1);
        let lw = &self.lines[line];
        let line_start = buffer.line_start_offset(line).unwrap_or(0);
        let rel = byte.saturating_sub(line_start) as u32;
        // A joined line's bytes before its first row start (or all of them,
        // when no row starts in it) are on the row above.
        if lw.row_starts.first().is_none_or(|&first| rel < first) {
            return self.rows.prefix(line).saturating_sub(1);
        }
        let row_in_line = lw
            .row_starts
            .partition_point(|&s| s <= rel)
            .saturating_sub(1);
        self.rows.prefix(line) + lw.virtual_above + row_in_line as u32
    }

    /// The viewport anchor — a line's start and the rows into it — that puts
    /// absolute visual row `row` at the top of a frame. The line is the one
    /// holding the row, or, when that line continues the one above, the
    /// first line of the run it belongs to (see [`joined_run`]), so the
    /// frame draws the run as the document does.
    pub fn anchor_of_row(&self, buffer: &Buffer, row: u32) -> (usize, usize) {
        let line = self.byte_of_row(buffer, row).line;
        let line = joined_run(buffer, line, &self.decorations).0;
        let row = row.min(self.total_rows().saturating_sub(1));
        (line, row.saturating_sub(self.line_first_row(line)) as usize)
    }

    /// Address of absolute visual row `row`. O(log lines).
    pub fn byte_of_row(&self, buffer: &Buffer, row: u32) -> RowAddr {
        let total = self.total_rows();
        let row = row.min(total.saturating_sub(1));
        if self.lines.is_empty() {
            return RowAddr {
                row,
                byte: 0,
                line: 0,
                row_in_line: 0,
                carry: RowCarry::default(),
                is_virtual: false,
            };
        }
        let line = self.rows.find(row).min(self.lines.len() - 1);
        let base = self.rows.prefix(line);
        let lw = &self.lines[line];
        let line_start = buffer.line_start_offset(line).unwrap_or(0);
        let row_in_line = row.saturating_sub(base);
        if row_in_line < lw.virtual_above {
            return RowAddr {
                row,
                byte: line_start,
                line,
                row_in_line: row_in_line as usize,
                carry: RowCarry::default(),
                is_virtual: true,
            };
        }
        let idx = (row_in_line - lw.virtual_above) as usize;
        if lw.row_starts.is_empty() {
            // Only virtual rows below a line that starts no row of its own.
            return RowAddr {
                row,
                byte: line_start,
                line,
                row_in_line: row_in_line as usize,
                carry: RowCarry::default(),
                is_virtual: true,
            };
        }
        if idx >= lw.row_starts.len() {
            // One of the rows drawn below the line's text.
            let last = lw.row_starts.len() - 1;
            return RowAddr {
                row,
                byte: line_start + lw.row_starts[last] as usize,
                line,
                row_in_line: row_in_line as usize,
                carry: RowCarry::default(),
                is_virtual: true,
            };
        }
        RowAddr {
            row,
            byte: line_start + lw.row_starts[idx] as usize,
            line,
            // Drawn-row offset, not `idx`: the virtual rows above are drawn too.
            row_in_line: row_in_line as usize,
            carry: lw.carries[idx],
            is_virtual: false,
        }
    }

    /// Nearest row at or before `row` that a render can start at.
    ///
    /// Returns `(start_row, skip)`: build from `start_row` and discard `skip`
    /// rows. A row opening with injected content the carry cannot reconstruct is
    /// not a valid entry point, so this walks back to one that is, falling back
    /// to the line's own first row (always valid — a logical line start needs no
    /// carry). `skip` is bounded by one logical line's rows, and is zero for the
    /// case this design exists for: a long line with no decorations, where every
    /// row is resumable.
    pub fn resumable_row_at_or_before(&self, buffer: &Buffer, row: u32) -> (u32, u32) {
        let addr = self.byte_of_row(buffer, row);
        if addr.is_virtual || self.lines.is_empty() {
            return (row, 0);
        }
        let lw = &self.lines[addr.line];
        if lw.resumable.is_empty() {
            return (row, 0);
        }
        // `row_in_line` is a drawn offset — virtual rows above the line count —
        // but `resumable` is indexed by wrap row. A non-virtual address is
        // always at or past the virtual block, so the subtraction is safe; the
        // walk-back distance is the same in both spaces.
        let mut idx = addr.row_in_line.saturating_sub(lw.virtual_above as usize);
        while idx > 0 && !lw.resumable[idx] {
            idx -= 1;
        }
        let skip = (addr.row_in_line.saturating_sub(lw.virtual_above as usize) - idx) as u32;
        (row - skip, skip)
    }

    // -- damage contract -----------------------------------------------------

    /// Throw the build away; the next query rebuilds from scratch.
    ///
    /// The big hammer, for changes with no expressible locality (buffer
    /// replaced wholesale). Decoration changes no longer come through here —
    /// `ensure_built` repairs them by diffing the stored snapshot against the
    /// fresh one.
    ///
    /// Its one caller is `EditorState::restore_displaced_markers`, which
    /// teleports marker positions on undo without any decoration version
    /// moving — the only change the version-keyed diff cannot see.
    ///
    /// The paths that replace a buffer's contents outright — file reload,
    /// auto-revert, `apply_bulk_edit`'s snapshot restore — still do not call
    /// it, relying instead on `buffer.version()` moving to route
    /// `ensure_built` to a full rebuild. That works, but it is an implicit
    /// dependency rather than a stated one: `damage_bytes` checks only
    /// `self.built`, so an edit arriving between such a replacement and the
    /// next render would repair lines that describe the *old* document and
    /// then mark the index current. A render always intervenes in practice.
    /// Calling this from those paths too is the explicit fix.
    pub fn damage_all(&mut self) {
        self.built = false;
    }

    /// Repair after a buffer edit.
    ///
    /// The `*_before` arguments describe the edit in pre-edit line coordinates:
    /// the line its start fell in, that line's start byte, and the line its
    /// removed span ended in. The caller has the pre-edit buffer, so it supplies
    /// them for free; reconstructing them here would mean keeping a shadow copy
    /// of the old line index.
    pub fn damage_bytes(
        &mut self,
        buffer: &mut Buffer,
        edit: EditDamage,
        line_ending: LineEnding,
        new_inputs: crate::view::line_wrap_cache::PipelineInputs,
    ) {
        if !self.built {
            return;
        }
        let Some(geometry) = self.geometry else {
            return;
        };
        // The snapshot mirrors the marker-backed decorations, which the edit
        // just shifted — shift the mirror the same way *before* any line is
        // rebuilt against it. (Repairs used to read the unshifted snapshot and
        // relied on the next decoration bump's full rebuild to heal the drift;
        // with decoration bumps now repaired by diffing against this snapshot,
        // it has to be kept honest instead.)
        self.decorations
            .shift_for_edit(edit.start, edit.removed, edit.inserted);
        // Adopt the post-edit *buffer* version, or the repair is wasted: every
        // edit changes it, and the next `ensure_built` would find the index
        // stale and rebuild the whole buffer from scratch — after this method
        // had just done the incremental work. Measured at ~26% of a keystroke
        // on a single-line file: the repair (10.5%) and then the full rebuild
        // (15.6%) that discarded it.
        //
        // Only the buffer component: this call describes a text edit, and the
        // decoration components answer a different question. If a decoration
        // batch landed since the last frame, its versions must still read as
        // stale afterwards so `ensure_built` diffs and repairs it — adopting
        // them here would swallow that change until the plugin's next bump.
        self.inputs.buffer = new_inputs.buffer;
        let new_last = buffer.get_line_number(edit.start + edit.inserted);
        let spans_lines = edit.line_end_before != edit.line_before || new_last != edit.line_before;
        let line_count = buffer.line_count().unwrap_or(1).max(1);

        // Not only about the line *count* changing: replacing "\na" with "\n"
        // spans two lines while leaving the count identical, and repairing only
        // the first would keep a stale layout for the second.
        if spans_lines || line_count != self.lines.len() {
            self.repair_span(
                buffer,
                geometry.rule,
                edit.line_before,
                edit.line_end_before,
                new_last,
                line_ending,
            );
            return;
        }

        self.repair_line(buffer, geometry.rule, edit, line_ending);
    }

    /// Rebuild old lines `[first, old_last]` as new lines `[first, new_last]`.
    ///
    /// Lines before `first` are untouched. Lines after keep their `LineWrap`
    /// unchanged — `row_starts` are line-relative, so a line that merely shifted
    /// in the buffer needs no work at all.
    fn repair_span(
        &mut self,
        buffer: &mut Buffer,
        rule: WrapRule,
        first: usize,
        old_last: usize,
        new_last: usize,
        line_ending: LineEnding,
    ) {
        // Whole runs of joined lines: a line's rows depend on the lines it
        // is joined to (see `joined_run`).
        let first = joined_run(buffer, first.min(new_last), &self.decorations).0;
        let run_end = joined_run(buffer, new_last, &self.decorations).1;
        let old_last = old_last + (run_end - new_last);
        let new_last = run_end;
        let first = first.min(self.lines.len());
        self.stats.lines_repaired += (new_last + 1).saturating_sub(first) as u64;
        let mut rebuilt = Vec::new();
        let mut line = first;
        while line <= new_last {
            // A run is laid out once for all its lines.
            let (run_first, run_last) = joined_run(buffer, line, &self.decorations);
            if run_last > run_first {
                let run = build_run(
                    buffer,
                    run_first,
                    run_last,
                    rule,
                    line_ending,
                    &self.decorations,
                );
                rebuilt.extend(run.into_iter().skip(line - run_first));
                line = run_last + 1;
                continue;
            }
            let vrows = line_virtual_rows(buffer, line, &self.decorations);
            rebuilt.push(build_line(
                buffer,
                line,
                rule,
                line_ending,
                vrows,
                &self.decorations,
            ));
            line += 1;
        }
        let end = (old_last + 1).min(self.lines.len());
        self.lines.splice(first..end, rebuilt);
        let counts: Vec<u32> = self.lines.iter().map(|l| l.total_rows()).collect();
        self.rows.rebuild(&counts);
    }

    /// Rewrap forward from the damaged row until the layout resynchronises.
    ///
    /// Correctness rests on [`RowCarry`] being the complete resume state: once a
    /// newly computed boundary lands on an old boundary shifted by the edit's
    /// delta *and* the carry matches, every later boundary must match too, so
    /// the tail can be spliced instead of recomputed.
    fn repair_line(
        &mut self,
        buffer: &mut Buffer,
        rule: WrapRule,
        edit: EditDamage,
        line_ending: LineEnding,
    ) {
        let line = edit.line_before;
        if line >= self.lines.len() {
            return;
        }
        // A line joined to its neighbours is laid out with them; the resume
        // below works within one line's own rows.
        let (first, last) = joined_run(buffer, line, &self.decorations);
        if last > first {
            self.rebuild_one(buffer, line, rule, line_ending);
            return;
        }
        let old_total = self.lines[line].total_rows();
        let rel_start = edit.start.saturating_sub(edit.line_start_before) as u32;
        let rel_end_old = edit.end_old().saturating_sub(edit.line_start_before) as u32;
        let delta = edit.delta();

        // Resume one row *before* the row containing the edit: the break that
        // ends a row is decided by the token that overflows it, which lives on
        // the next row. Resuming at the damaged row itself would miss text
        // reflowing backwards when the edit shrinks it, and a row disappearing
        // entirely when its content is deleted.
        let damaged = self.lines[line]
            .row_starts
            .partition_point(|&s| s <= rel_start)
            .saturating_sub(1);
        let mut resume_idx = damaged.saturating_sub(1);
        while resume_idx > 0 && !self.lines[line].resumable[resume_idx] {
            resume_idx -= 1;
        }
        if !self.lines[line].resumable[resume_idx] {
            self.rebuild_one(buffer, line, rule, line_ending);
            return;
        }

        let vrows = line_virtual_rows(buffer, line, &self.decorations);
        let line_start = buffer.line_start_offset(line).unwrap_or(0);
        let resume_rel = self.lines[line].row_starts[resume_idx];
        let resume_carry = self.lines[line].carries[resume_idx];
        let resume_byte = line_start + resume_rel as usize;

        // Resync also requires the tail to be pure shifted source: past the last
        // decoration in the line. Beyond such a point the overlay reattaches to
        // different tokens, so "same byte, same carry" would not imply "same
        // continuation". With decorations applied by later passes rather than
        // here, that floor is just the edit's end.
        let resync_floor = rel_end_old;

        // Read from the resume row rather than the line's start, and only as
        // far as the layout takes to resync: repair is meant to cost rows, not
        // the line. A decorated line is read whole, since its decorations
        // reach across any cut; a plain one in windows that grow until the
        // rows realign, which is usually well before the line ends.
        let edit_end = (edit.start + edit.inserted).max(resume_byte);
        let window_chars =
            edit_end - resume_byte + REPAIR_WINDOW_ROWS * rule.available_width().max(1);
        let mut reader =
            TailReader::new(buffer, line, &self.decorations, resume_byte, window_chars);
        let stream = match &mut reader {
            Some(reader) => LineStream::verbatim(reader.next_chunk(
                buffer,
                line_ending,
                &self.decorations.folds,
            )),
            None => {
                let line_end = buffer
                    .line_start_offset(line + 1)
                    .unwrap_or_else(|| buffer.len())
                    .min(buffer.len());
                self.stats.repair_bytes_read += line_end.saturating_sub(resume_byte) as u64;
                line_token_stream(
                    buffer,
                    line,
                    line_ending,
                    &self.decorations,
                    Some(resume_byte),
                )
            }
        };

        // The *new* stream may not be resumable at this byte at all — it can
        // open the row with injected content the carry cannot reconstruct, or
        // reach into it with a conceal's replacement — and the resume byte may
        // no longer address anything while the line still has content. Either
        // way the line is laid out from its start instead.
        let Some(mut tail) = stream.resume_at(resume_byte) else {
            self.rebuild_one(buffer, line, rule, line_ending);
            return;
        };
        if tail.is_empty() && !stream.is_empty() {
            self.rebuild_one(buffer, line, rule, line_ending);
            return;
        }

        let mut machine = WrapMachine::resume(rule, resume_carry);
        let mut new_starts: Vec<u32> = Vec::new();
        let mut new_carries: Vec<RowCarry> = Vec::new();
        let mut new_resumable: Vec<bool> = Vec::new();
        let mut sealed = 0usize;
        let mut prev_rel = resume_rel;
        let mut resync_at: Option<usize> = None;

        'read: loop {
            for token in tail {
                machine.feed(token);
                if let Some(hit) = absorb_rows(
                    &machine,
                    line_start,
                    resume_rel,
                    &mut sealed,
                    &mut prev_rel,
                    &mut new_starts,
                    &mut new_carries,
                    &mut new_resumable,
                    &self.lines[line],
                    resume_idx,
                    resync_floor,
                    delta,
                ) {
                    resync_at = Some(hit);
                    break 'read;
                }
            }
            match reader.as_mut().filter(|r| !r.is_done()) {
                Some(reader) => {
                    tail = reader.next_chunk(buffer, line_ending, &self.decorations.folds);
                }
                None => break,
            }
        }
        if let Some(reader) = &reader {
            self.stats.repair_bytes_read += reader.bytes_read() as u64;
        }
        if resync_at.is_none() {
            let finished = machine.finish();
            absorb_finished(
                &finished,
                line_start,
                resume_rel,
                &mut sealed,
                &mut prev_rel,
                &mut new_starts,
                &mut new_carries,
                &mut new_resumable,
            );
        }

        let old = &self.lines[line];
        let (mut starts, mut carries, mut resumable) = if let Some(k) = resync_at {
            // Drop the provisional row that matched — the spliced tail supplies it.
            let keep = new_starts.len().saturating_sub(1);
            let mut s: Vec<u32> = old.row_starts[..resume_idx].to_vec();
            let mut c: Vec<RowCarry> = old.carries[..resume_idx].to_vec();
            let mut r: Vec<bool> = old.resumable[..resume_idx].to_vec();
            s.extend_from_slice(&new_starts[..keep]);
            c.extend_from_slice(&new_carries[..keep]);
            r.extend_from_slice(&new_resumable[..keep]);
            s.extend(
                old.row_starts[k..]
                    .iter()
                    .map(|&v| (v as i64 + delta).max(0) as u32),
            );
            c.extend_from_slice(&old.carries[k..]);
            r.extend_from_slice(&old.resumable[k..]);
            (s, c, r)
        } else {
            let mut s: Vec<u32> = old.row_starts[..resume_idx].to_vec();
            let mut c: Vec<RowCarry> = old.carries[..resume_idx].to_vec();
            let mut r: Vec<bool> = old.resumable[..resume_idx].to_vec();
            s.extend_from_slice(&new_starts);
            c.extend_from_slice(&new_carries);
            r.extend_from_slice(&new_resumable);
            (s, c, r)
        };

        if starts.is_empty() {
            // The resumed region held every row and the edit emptied it. A
            // logical line always occupies at least one row.
            starts = vec![0];
            carries = vec![RowCarry::default()];
            resumable = vec![true];
        }

        // Every field `build_line` sets has to be refreshed here too, or a
        // repaired line and a rebuilt one describe the same text differently.
        // `hidden` is the easy one to forget: it gates `total_rows()` to zero,
        // so a stale one hides or reveals a line's whole row budget.
        let line_start = buffer.line_start_offset(line).unwrap_or(0);
        let line_end = buffer
            .line_start_offset(line + 1)
            .unwrap_or_else(|| buffer.len())
            .min(buffer.len());
        let hidden = self.decorations.line_is_hidden(line_start, line_end);

        let lw = &mut self.lines[line];
        lw.row_starts = starts;
        lw.carries = carries;
        lw.resumable = resumable;
        lw.virtual_rows = vrows;
        lw.virtual_above = self.decorations.virtual_rows_above_in(line_start, line_end);
        lw.hidden = hidden;
        let new_total = lw.total_rows();
        self.rows.set(line, old_total, new_total);
        self.stats.lines_repaired += 1;
    }

    fn rebuild_one(
        &mut self,
        buffer: &mut Buffer,
        line: usize,
        rule: WrapRule,
        line_ending: LineEnding,
    ) -> usize {
        let (first, last) = joined_run(buffer, line, &self.decorations);
        let rebuilt = if last > first {
            build_run(buffer, first, last, rule, line_ending, &self.decorations)
        } else {
            let vrows = line_virtual_rows(buffer, line, &self.decorations);
            vec![build_line(
                buffer,
                line,
                rule,
                line_ending,
                vrows,
                &self.decorations,
            )]
        };
        for (line, lw) in (first..).zip(rebuilt) {
            if line >= self.lines.len() {
                break;
            }
            let old_total = self.lines[line].total_rows();
            self.lines[line] = lw;
            let new_total = self.lines[line].total_rows();
            self.rows.set(line, old_total, new_total);
            self.stats.lines_repaired += 1;
        }
        last
    }
}

/// Rows past the edit a repair's first window reaches.
///
/// An edit that leaves every break where it was resyncs on the next row; one
/// that moves a word across a break shifts the rows after it until both
/// layouts happen to break at the same word, which on prose takes a few
/// dozen. Later windows double, so this only sets where the doubling starts —
/// and `build_base_tokens` never reads fewer than 1024 characters, so on a
/// pane narrower than about 128 columns the first window is that floor.
const REPAIR_WINDOW_ROWS: usize = 8;

/// A buffer mutation, as the damage contract sees it.
#[derive(Debug, Clone, Copy)]
pub struct EditDamage {
    pub start: usize,
    pub removed: usize,
    pub inserted: usize,
    /// Logical line `start` fell in, before the edit.
    pub line_before: usize,
    /// Start byte of `line_before`, before the edit.
    pub line_start_before: usize,
    /// Logical line the removed span ended in, before the edit.
    pub line_end_before: usize,
}

impl EditDamage {
    pub fn delta(&self) -> i64 {
        self.inserted as i64 - self.removed as i64
    }

    pub fn end_old(&self) -> usize {
        self.start + self.removed
    }
}

/// Virtual rows anchored in `line`, resolved from the decoration snapshot.
fn line_virtual_rows(buffer: &mut Buffer, line: usize, decorations: &IndexDecorations) -> u32 {
    if decorations.virtual_lines.is_empty() {
        return 0;
    }
    let start = buffer.line_start_offset(line).unwrap_or(0);
    let end = buffer
        .line_start_offset(line + 1)
        .unwrap_or_else(|| buffer.len())
        .min(buffer.len());
    decorations.virtual_rows_in(start, end)
}

/// Canonical token stream for one logical line: the renderer's decoration chain.
///
/// Runs exactly what `build_view_data` runs — soft breaks, then conceals, then
/// inline hints — because rows the index reports have to be the rows that get
/// drawn. Wrapping the raw line instead was the gap `wrap_index_models_layout`
/// papered over: markdown_compose wraps each paragraph to its own narrower
/// width, so an index blind to that under-counts and scrolling clamps before
/// the end of the buffer.
fn line_token_stream(
    buffer: &mut Buffer,
    line: usize,
    line_ending: LineEnding,
    decorations: &IndexDecorations,
    from_byte: Option<usize>,
) -> LineStream {
    use crate::view::ui::split_rendering::transforms::{
        apply_conceal_ranges, apply_soft_breaks, splice_inline_virtual_text,
    };

    let mut tokens = build_line_tokens_from(
        buffer,
        line,
        line_ending,
        &decorations.folds,
        from_byte,
        None,
    );
    if decorations.is_empty() {
        return LineStream::verbatim(tokens);
    }
    let line_start = buffer.line_start_offset(line).unwrap_or(0);
    let line_end = buffer
        .line_start_offset(line + 1)
        .unwrap_or_else(|| buffer.len())
        .min(buffer.len());
    let (breaks, conceals, hints) = decorations.for_line(line_start, line_end);
    if !breaks.is_empty() {
        tokens = apply_soft_breaks(tokens, &breaks);
    }
    if !conceals.is_empty() {
        tokens = apply_conceal_ranges(tokens, &conceals);
    }
    if !hints.is_empty() {
        tokens = splice_inline_virtual_text(tokens, &hints);
    }
    // Only the conceal pass substitutes text for source bytes: soft breaks and
    // inline hints inject tokens with no anchor at all, and both split source
    // text without disturbing the bytes it stands for.
    LineStream::new(tokens, &conceals)
}

/// A plain line's tail, read in windows that grow until the caller has
/// enough of it.
///
/// A repair stops reading at the row where the new layout lands back on the
/// old one, which is usually a few rows past the edit and sometimes a few
/// dozen; reading the line's whole tail to get there made every keystroke on
/// a long soft-wrapped line O(line) again (issue #3631).
///
/// Each window's tokens are the full tail's, in order: text merges across the
/// reader's pieces, so a window cut short differs from a full read only in
/// its last token, which may be a word cut in two. A cut word wraps
/// differently from the whole one, so that token is held back and the next
/// window starts at its first byte. Fed one after another, the windows are
/// exactly the stream a single read would have produced.
///
/// A window holding nothing but its cut token — a line with no spaces in it
/// (minified JSON, base64, CJK prose) is a single token from end to end —
/// gives up on windows and reads the rest in one go. Doubling instead would
/// read such a token about three times over to find its end; this reads it
/// once, as the whole-tail read did.
///
/// Decorated lines are not read this way: soft breaks, conceals and hints
/// reach across a cut, and a conceal half inside a window would substitute
/// differently from the whole one. Nor are lines a fold starts inside of:
/// the tokenizer applies a fold only at the boundaries of what it reads, so
/// a window restarting inside one would skip bytes the full read draws.
/// Folds start at line starts once resolved, so this is the transient state
/// a line join leaves behind.
struct TailReader {
    line: usize,
    line_end: usize,
    next: usize,
    chars: usize,
    done: bool,
    bytes_read: usize,
}

impl TailReader {
    /// `None` when `line` carries decorations, or a fold starts inside it.
    fn new(
        buffer: &mut Buffer,
        line: usize,
        decorations: &IndexDecorations,
        from_byte: usize,
        chars: usize,
    ) -> Option<Self> {
        let line_start = buffer.line_start_offset(line).unwrap_or(0);
        let line_end = buffer
            .line_start_offset(line + 1)
            .unwrap_or_else(|| buffer.len())
            .min(buffer.len());
        if !decorations.is_empty() {
            let (breaks, conceals, hints) = decorations.for_line(line_start, line_end);
            if !breaks.is_empty() || !conceals.is_empty() || !hints.is_empty() {
                return None;
            }
            if decorations
                .folds
                .iter()
                .any(|f| f.start > line_start && f.start < line_end)
            {
                return None;
            }
        }
        Some(Self {
            line,
            line_end,
            next: from_byte,
            chars: chars.max(1),
            done: false,
            bytes_read: 0,
        })
    }

    fn is_done(&self) -> bool {
        self.done
    }

    /// Source bytes tokenised so far, re-reads included.
    fn bytes_read(&self) -> usize {
        self.bytes_read
    }

    /// The next window, continuing exactly where the previous one stopped.
    fn next_chunk(
        &mut self,
        buffer: &mut Buffer,
        line_ending: LineEnding,
        folds: &[std::ops::Range<usize>],
    ) -> Vec<ViewTokenWire> {
        loop {
            // Characters never outnumber bytes, so a tail this short cannot be
            // cut: read it unbounded and finish.
            let complete = self.line_end.saturating_sub(self.next) <= self.chars;
            let budget = (!complete).then_some(self.chars);
            let mut tokens = build_line_tokens_from(
                buffer,
                self.line,
                line_ending,
                folds,
                Some(self.next),
                budget,
            );
            if complete {
                self.bytes_read += self.line_end.saturating_sub(self.next);
                self.done = true;
                return tokens;
            }
            let read_to = tokens
                .last()
                .and_then(token_source_end)
                .unwrap_or(self.next);
            self.bytes_read += read_to.saturating_sub(self.next);
            self.chars = self.chars.saturating_mul(2);
            let held_back = tokens.pop().and_then(|t| t.source_offset);
            match held_back {
                Some(at) if at > self.next && !tokens.is_empty() => {
                    self.next = at;
                    return tokens;
                }
                // One token wider than the whole window: its end is unknown
                // until it is read whole, so read everything left.
                _ => self.chars = usize::MAX,
            }
        }
    }
}

/// The byte just past what `token` stands for in the source.
fn token_source_end(token: &ViewTokenWire) -> Option<usize> {
    let start = token.source_offset?;
    Some(match &token.kind {
        ViewTokenWireKind::Text(text) => start + text.len(),
        _ => start + 1,
    })
}

/// Wrap one logical line from scratch.
///
/// Built from the *real* tokenizer rather than from raw line text: the
/// count-only mirrors this replaces wrapped a single synthetic `Text` token, so
/// the `Space`-overflow back-up (issue #1363) — which only fires on `Space`
/// tokens — never ran in them, and their counts could differ from what the
/// renderer drew. Sharing the tokenizer makes that class of drift impossible.
/// Drawn row starts of one line under `decorations`, line-relative.
///
/// The render path's cursor-line expansion: the index is canonical, but the
/// frame draws the cursor's line cursor-aware, and placement must target the
/// row the cursor is *drawn* on. Same pipeline as [`build_line`], for exactly
/// one line, with cursor-aware decorations resolved by the caller.
pub(crate) fn line_drawn_row_starts(
    buffer: &mut Buffer,
    line: usize,
    rule: WrapRule,
    line_ending: LineEnding,
    decorations: &IndexDecorations,
) -> Vec<u32> {
    let line_start = buffer.line_start_offset(line).unwrap_or(0);
    let tokens = line_token_stream(buffer, line, line_ending, decorations, None).into_tokens();
    let out = WrapMachine::run(tokens, rule);
    let (row_starts, _, _) = rows_to_starts(&out, line_start, 0);
    row_starts
}

/// One-row shortcut for wrap-off lines, bypassing tokenisation entirely.
///
/// With soft wrap off the rule is a `Chop` safety bound, so a line shorter
/// than that bound cannot break and occupies exactly one row. Deriving that
/// row from the line's byte range is the same answer the machine reaches,
/// so this is a shortcut rather than a second opinion — the count-only
/// mirrors this module warns about were a *reimplementation* of wrapping,
/// which is what made them drift.
///
/// Returns `None` for anything the reasoning does not cover, so the full
/// pipeline stays the default. `flat_matches_full_pipeline` holds the two
/// against each other across the shapes that reach it.
fn try_build_line_flat(
    buffer: &mut Buffer,
    line: usize,
    rule: WrapRule,
    virtual_rows: u32,
    decorations: &IndexDecorations,
) -> Option<LineWrap> {
    let WrapRule::Chop { chars } = rule else {
        return None;
    };
    // Decorations splice, conceal and break the token stream; all of that
    // is row structure this shortcut cannot see.
    if !decorations.is_empty() {
        return None;
    }
    let line_start = buffer.line_start_offset(line)?;
    let line_end = buffer
        .line_start_offset(line + 1)
        .unwrap_or_else(|| buffer.len())
        .min(buffer.len());
    let span = line_end.saturating_sub(line_start);
    // A char is at least one byte, so a byte count under the bound puts the
    // character count under it too — conservative in the safe direction.
    if span >= chars {
        return None;
    }
    // A line with no source bytes of its own produces a row the pipeline
    // marks unresumable, having no source token to resume at. Rather than
    // reproduce that reasoning, decline anything short enough to be one:
    // two bytes covers an empty line under either line ending.
    if span <= 2 {
        return None;
    }
    Some(LineWrap {
        row_starts: vec![0],
        carries: vec![RowCarry::default()],
        resumable: vec![true],
        virtual_rows,
        virtual_above: decorations.virtual_rows_above_in(line_start, line_end),
        hidden: false,
    })
}

fn build_line(
    buffer: &mut Buffer,
    line: usize,
    rule: WrapRule,
    line_ending: LineEnding,
    virtual_rows: u32,
    decorations: &IndexDecorations,
) -> LineWrap {
    let (first, last) = joined_run(buffer, line, decorations);
    if last > first {
        return build_run(buffer, first, last, rule, line_ending, decorations)
            .swap_remove(line - first);
    }
    let line_start = buffer.line_start_offset(line).unwrap_or(0);
    let tokens = line_token_stream(buffer, line, line_ending, decorations, None).into_tokens();
    let out = WrapMachine::run(tokens, rule);
    let (row_starts, carries, resumable) = rows_to_starts(&out, line_start, 0);
    let line_end = buffer
        .line_start_offset(line + 1)
        .unwrap_or_else(|| buffer.len())
        .min(buffer.len());
    LineWrap {
        row_starts,
        carries,
        resumable,
        virtual_rows,
        virtual_above: decorations.virtual_rows_above_in(line_start, line_end),
        hidden: decorations.line_is_hidden(line_start, line_end),
    }
}

/// A conceal starting further than this before a line break is not looked
/// for as one hiding it (see [`IndexDecorations::hides_line_break`]).
const JOIN_LOOKBACK: usize = 4096;
/// Lines one run may hold, so a pathological join chain costs a bounded
/// layout: runs are cut at multiples of it (see [`joined_run`]).
const MAX_RUN_LINES: usize = 256;

/// The lines `first..=last` drawn as one run with `line`: joined across line
/// breaks a conceal hides, as markdown_compose joins a paragraph written over
/// several lines. The renderer draws such a run as one stream of rows, so a
/// row can start in one line and end in the next — laid out line by line,
/// each line from column 0, the run gains rows the screen doesn't have, and a
/// scroll stepping onto one of them doesn't move the view.
fn joined_run(buffer: &Buffer, line: usize, decorations: &IndexDecorations) -> (usize, usize) {
    if decorations.conceals.is_empty() {
        return (line, line);
    }
    // Whether the break ending line `l` is hidden, and nothing is drawn
    // between the two lines: the renderer puts a line's virtual lines below
    // it where it ends, and the next line's above it where it starts, which
    // breaks the run there whatever the conceal says.
    let joins_next = |l: usize| -> bool {
        let (Some(start), Some(next)) =
            (buffer.line_start_offset(l), buffer.line_start_offset(l + 1))
        else {
            return false;
        };
        if next == 0 || next > buffer.len() || !decorations.hides_line_break(next - 1) {
            return false;
        }
        let after = buffer
            .line_start_offset(l + 2)
            .unwrap_or_else(|| buffer.len())
            .min(buffer.len());
        let below = decorations.virtual_rows_in(start, next)
            - decorations.virtual_rows_above_in(start, next);
        below == 0 && decorations.virtual_rows_above_in(next, after) == 0
    };
    // Runs never cross a multiple of `MAX_RUN_LINES`, so every line of one
    // finds the same bounds — a window centred on the asking line would give
    // overlapping runs — and a chain longer than that is cut into blocks.
    let mut first = line;
    while !first.is_multiple_of(MAX_RUN_LINES) && joins_next(first - 1) {
        first -= 1;
    }
    let mut last = line;
    while !(last + 1).is_multiple_of(MAX_RUN_LINES) && joins_next(last) {
        last += 1;
    }
    (first, last)
}

/// Lay out the joined run `first..=last` (see [`joined_run`]) as the renderer
/// draws it — one token stream, decorated as a whole — and give each line the
/// rows that start inside it.
fn build_run(
    buffer: &mut Buffer,
    first: usize,
    last: usize,
    rule: WrapRule,
    line_ending: LineEnding,
    decorations: &IndexDecorations,
) -> Vec<LineWrap> {
    use crate::view::ui::split_rendering::transforms::{
        apply_conceal_ranges, apply_soft_breaks, splice_inline_virtual_text,
    };
    let starts: Vec<usize> = (first..=last + 1)
        .map(|l| {
            buffer
                .line_start_offset(l)
                .unwrap_or_else(|| buffer.len())
                .min(buffer.len())
        })
        .collect();
    let mut tokens = Vec::new();
    for line in first..=last {
        tokens.extend(build_line_tokens_from(
            buffer,
            line,
            line_ending,
            &decorations.folds,
            None,
            None,
        ));
    }
    let lines = last - first + 1;
    let (breaks, conceals, hints) = decorations.for_line(starts[0], starts[lines]);
    if !breaks.is_empty() {
        tokens = apply_soft_breaks(tokens, &breaks);
    }
    if !conceals.is_empty() {
        tokens = apply_conceal_ranges(tokens, &conceals);
    }
    if !hints.is_empty() {
        tokens = splice_inline_virtual_text(tokens, &hints);
    }
    let out = WrapMachine::run(tokens, rule);

    let mut row_starts: Vec<Vec<u32>> = vec![Vec::new(); lines];
    let mut carries: Vec<Vec<RowCarry>> = vec![Vec::new(); lines];
    let mut resumable: Vec<Vec<bool>> = vec![Vec::new(); lines];
    let mut at = 0usize;
    for (i, row) in out.rows.iter().enumerate() {
        // The line the row starts in: where its first source byte is. A row
        // with none (all injected) stays with the row before it.
        if i > 0 {
            if let Some(b) = row.source_byte {
                at = at.max(
                    starts[..lines]
                        .partition_point(|&s| s <= b)
                        .saturating_sub(1),
                );
            }
        }
        let rel = match (i, row.source_byte) {
            (0, _) => 0,
            (_, Some(b)) => b.saturating_sub(starts[at]) as u32,
            (_, None) => row_starts[at].last().copied().unwrap_or(0),
        };
        row_starts[at].push(rel);
        carries[at].push(row.carry);
        // Resuming into a later line of the run would begin a row the run
        // doesn't have: only the first line's rows are resumed at.
        resumable[at].push(at == 0 && row_is_resumable(row, &out.tokens));
    }
    if row_starts[0].is_empty() {
        row_starts[0].push(0);
        carries[0].push(RowCarry::default());
        resumable[0].push(true);
    }
    (0..lines)
        .map(|k| {
            let line = first + k;
            let (start, end) = (starts[k], starts[k + 1]);
            LineWrap {
                row_starts: std::mem::take(&mut row_starts[k]),
                carries: std::mem::take(&mut carries[k]),
                resumable: std::mem::take(&mut resumable[k]),
                virtual_rows: line_virtual_rows(buffer, line, decorations),
                virtual_above: decorations.virtual_rows_above_in(start, end),
                hidden: decorations.line_is_hidden(start, end),
            }
        })
        .collect()
}

/// Row infos → line-relative starts, carries, and resumability.
///
/// A row can be all-injected and carry no source byte of its own; it still
/// occupies a row, and its start is taken to be the previous row's, which keeps
/// `byte_of_row` monotonic.
fn rows_to_starts(
    out: &WrapOutput,
    line_start: usize,
    first_rel: u32,
) -> (Vec<u32>, Vec<RowCarry>, Vec<bool>) {
    let mut starts = Vec::with_capacity(out.rows.len());
    let mut carries = Vec::with_capacity(out.rows.len());
    let mut resumable = Vec::with_capacity(out.rows.len());
    let mut prev = first_rel;
    for (i, row) in out.rows.iter().enumerate() {
        let rel = if i == 0 {
            first_rel
        } else {
            match row.source_byte {
                Some(b) => b.saturating_sub(line_start) as u32,
                None => prev,
            }
        };
        starts.push(rel);
        carries.push(row.carry);
        resumable.push(row_is_resumable(row, &out.tokens));
        prev = rel;
    }
    if starts.is_empty() {
        starts.push(first_rel);
        carries.push(RowCarry::default());
        resumable.push(true);
    }
    (starts, carries, resumable)
}

/// Can this row be rebuilt from its source byte and carry alone?
///
/// Yes when its first token — after any hanging indent, which the carry
/// reconstructs — is the source token the row starts at.
fn row_is_resumable(row: &RowInfo, tokens: &[ViewTokenWire]) -> bool {
    let Some(source_byte) = row.source_byte else {
        return false;
    };
    let mut idx = row.token_start;
    if let Some(t) = tokens.get(idx) {
        if t.source_offset.is_none() {
            if let ViewTokenWireKind::Text(s) = &t.kind {
                if s.len() == row.carry.line_indent && s.bytes().all(|b| b == b' ') {
                    idx += 1;
                }
            }
        }
    }
    tokens.get(idx).and_then(|t| t.source_offset) == Some(source_byte)
}

/// What a token's `source_offset` claims about its text.
///
/// [`ViewTokenWire`] records *where* a token is anchored and says nothing about
/// whether its text is the bytes found there, yet a decorated stream carries
/// both kinds: plain source text *is* the buffer's bytes, while a conceal's
/// replacement is anchored at the range it hides and draws glyphs that are not
/// those bytes at all (a whole `---` renders as one `─`). Resuming a layout
/// part-way through a token means cutting its text at a source byte, which is
/// meaningful only for the first kind — on the second the cut landed inside a
/// multi-byte glyph and panicked the editor on a keystroke. Carrying the
/// distinction in the type is what makes the meaningless cut unwritable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SourceExtent {
    /// Injected by a decoration or by wrapping: no source bytes at all.
    Injected,
    /// The token's text *is* the buffer's bytes from its `source_offset`, so a
    /// source byte inside it addresses the same character in both.
    Verbatim,
    /// The token stands in for source bytes up to `end`, and its text is not
    /// those bytes. All or nothing: there is no "rest of it" to resume from.
    Substituted { end: usize },
}

/// One token of a [`LineStream`], with what its anchor means.
#[derive(Debug, Clone)]
struct StreamToken {
    token: ViewTokenWire,
    extent: SourceExtent,
}

/// One logical line's token stream, addressable by source byte.
///
/// Built once, where the decoration transforms run and the conceal ranges that
/// substituted text are still in hand — nothing downstream can recover that
/// from the tokens alone.
#[derive(Debug)]
struct LineStream {
    tokens: Vec<StreamToken>,
}

impl LineStream {
    /// Classify `tokens` against the `conceals` that were applied to them.
    ///
    /// Conceals are sorted by start and may overlap, so containment is decided
    /// against a running maximum of their ends: any range that starts at or
    /// before a token and ends after it contains it. Erring towards
    /// `Substituted` only costs a line rebuild; erring the other way would
    /// hand the resume a token it must not cut, which is the bug.
    fn new(
        tokens: Vec<ViewTokenWire>,
        conceals: &[(std::ops::Range<usize>, Option<&str>)],
    ) -> Self {
        let mut max_end: Vec<usize> = Vec::with_capacity(conceals.len());
        let mut running = 0usize;
        for (r, _) in conceals {
            running = running.max(r.end);
            max_end.push(running);
        }
        let extent_of = |offset: usize| -> SourceExtent {
            let i = conceals.partition_point(|(r, _)| r.start <= offset);
            match i.checked_sub(1) {
                Some(i) if max_end[i] > offset => SourceExtent::Substituted { end: max_end[i] },
                _ => SourceExtent::Verbatim,
            }
        };
        Self {
            tokens: tokens
                .into_iter()
                .map(|token| {
                    let extent = match token.source_offset {
                        None => SourceExtent::Injected,
                        Some(offset) => extent_of(offset),
                    };
                    StreamToken { token, extent }
                })
                .collect(),
        }
    }

    /// A stream nothing has substituted into: every anchored token is source.
    fn verbatim(tokens: Vec<ViewTokenWire>) -> Self {
        Self::new(tokens, &[])
    }

    fn is_empty(&self) -> bool {
        self.tokens.is_empty()
    }

    /// The tokens themselves, for a layout that starts at the line's own start
    /// and so never addresses the stream by byte.
    fn into_tokens(self) -> Vec<ViewTokenWire> {
        self.tokens.into_iter().map(|t| t.token).collect()
    }

    /// The sub-stream to resume layout from at absolute source `byte`, or
    /// `None` when this stream cannot be resumed there and the line has to be
    /// laid out from its start instead.
    ///
    /// Strictly source-addressed: injected tokens before the first source token
    /// at or after `byte` are not included, and a row that opens with injected
    /// content the carry cannot reconstruct — a hint, a soft break's prefix —
    /// is not resumable at all. Decorations move with the text on an edit, so
    /// such content can land on a row that previously started with plain
    /// source; the row's stored flag describes the *old* stream and this checks
    /// the new one.
    ///
    /// `byte` inside a [`SourceExtent::Substituted`] token is the case that
    /// used to panic: a conceal reaching across a line start (a compose-mode
    /// paragraph join does exactly that) leaves the line's stream opening with
    /// a replacement anchored on the line above, and the line's own first byte
    /// falls inside it.
    fn resume_at(&self, byte: usize) -> Option<Vec<ViewTokenWire>> {
        let mut out: Vec<ViewTokenWire> = Vec::new();
        let mut prev_injected = false;
        for st in &self.tokens {
            if !out.is_empty() {
                out.push(st.token.clone());
                continue;
            }
            // No source bytes at all: a wrap break, a hanging indent, an
            // inline hint. A row opening with one cannot be resumed into.
            let (Some(offset), SourceExtent::Verbatim | SourceExtent::Substituted { .. }) =
                (st.token.source_offset, st.extent)
            else {
                prev_injected = true;
                continue;
            };
            let substituted_until = match st.extent {
                SourceExtent::Substituted { end } => Some(end),
                _ => None,
            };
            if offset >= byte {
                if prev_injected {
                    return None;
                }
                out.push(st.token.clone());
                continue;
            }
            match substituted_until {
                // Ends before the resume point: already laid out, skip it.
                Some(end) if end <= byte => prev_injected = false,
                // `byte` is inside the bytes this token stands in for. Its
                // glyphs are not those bytes, so no suffix of it is the tail.
                Some(_) => return None,
                None => {
                    let ViewTokenWireKind::Text(text) = &st.token.kind else {
                        // Every other kind is one source byte wide, and
                        // `offset < byte` puts it wholly behind the resume.
                        prev_injected = false;
                        continue;
                    };
                    let cut = byte - offset;
                    if cut >= text.len() {
                        prev_injected = false;
                        continue;
                    }
                    // The boundary check is about `byte`, not about this
                    // token: a row start is recorded at a character boundary,
                    // but it comes from the *old* layout and is shifted
                    // arithmetically, so this is the one place that can prove
                    // it still addresses a character. Verbatim text mirrors the
                    // buffer, so its boundaries are the buffer's.
                    if prev_injected || !text.is_char_boundary(cut) {
                        return None;
                    }
                    out.push(ViewTokenWire {
                        source_offset: Some(byte),
                        kind: ViewTokenWireKind::Text(text[cut..].to_string()),
                        style: st.token.style.clone(),
                    });
                }
            }
        }
        Some(out)
    }
}

/// Seal rows the machine has completed; return the old row index resynced to.
#[allow(clippy::too_many_arguments)]
fn absorb_rows(
    machine: &WrapMachine,
    line_start: usize,
    resume_rel: u32,
    sealed: &mut usize,
    prev_rel: &mut u32,
    new_starts: &mut Vec<u32>,
    new_carries: &mut Vec<RowCarry>,
    new_resumable: &mut Vec<bool>,
    old: &LineWrap,
    resume_idx: usize,
    resync_floor: u32,
    delta: i64,
) -> Option<usize> {
    while machine.rows_so_far().len() > *sealed {
        let row = machine.rows_so_far()[*sealed];
        *sealed += 1;
        let rel = if *sealed == 1 {
            resume_rel
        } else {
            match row.source_byte {
                Some(b) => b.saturating_sub(line_start) as u32,
                None => *prev_rel,
            }
        };
        let resumable = *sealed == 1 || row_is_resumable(&row, machine.tokens_so_far());
        new_starts.push(rel);
        new_carries.push(row.carry);
        new_resumable.push(resumable);
        *prev_rel = rel;
        // Resync claims that from here on the old layout is the new one shifted
        // by `delta`, which holds only if "this byte, this carry" *identifies*
        // the row — that is, if the row is a resume point on both sides. A row
        // opening with injected content is not: its start is the first source
        // byte it happens to contain, while its columns begin with a
        // decoration's spill-over (a conceal replacement wider than the row's
        // remaining width leaves its tail at the head of the next row). Two such
        // rows can share a start byte and a carry and still run out of width at
        // different bytes, which spliced a tail that was three bytes off.
        if new_starts.len() > 1 && resumable {
            for k in (resume_idx + 1)..old.row_starts.len() {
                if old.row_starts[k] < resync_floor || !old.resumable[k] {
                    continue;
                }
                if (old.row_starts[k] as i64 + delta) == rel as i64 && old.carries[k] == row.carry {
                    return Some(k);
                }
            }
        }
    }
    None
}

#[allow(clippy::too_many_arguments)]
fn absorb_finished(
    out: &WrapOutput,
    line_start: usize,
    resume_rel: u32,
    sealed: &mut usize,
    prev_rel: &mut u32,
    new_starts: &mut Vec<u32>,
    new_carries: &mut Vec<RowCarry>,
    new_resumable: &mut Vec<bool>,
) {
    while out.rows.len() > *sealed {
        let row = out.rows[*sealed];
        *sealed += 1;
        let rel = if *sealed == 1 {
            resume_rel
        } else {
            match row.source_byte {
                Some(b) => b.saturating_sub(line_start) as u32,
                None => *prev_rel,
            }
        };
        new_starts.push(rel);
        new_carries.push(row.carry);
        new_resumable.push(if *sealed == 1 {
            true
        } else {
            row_is_resumable(&row, &out.tokens)
        });
        *prev_rel = rel;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The index keeps its own copy of the decoration anchors and shifts them
    /// itself, so it has to model each anchor the way the marker tree does.
    /// Inlay hints ask for left-gravity markers (issue #722); if the snapshot
    /// kept assuming right gravity, an insertion at a hint's anchor would move
    /// the index's copy onto the next line while the renderer drew it on this
    /// one — the same wrong-until-the-server-answers window the fix closed,
    /// just moved from the renderer into the coordinate service.
    #[test]
    fn inline_hint_anchors_shift_by_their_own_gravity() {
        use crate::view::ui::split_rendering::transforms::InlineHint;
        use crate::view::virtual_text::{MarkerGravity, VirtualTextPosition};

        let hint = |anchor: usize, gravity: MarkerGravity| InlineHint {
            anchor,
            text: ": Duration".to_string(),
            position: VirtualTextPosition::BeforeChar,
            pad_to_column: None,
            style: None,
            gravity,
            pad_with_space: true,
        };

        let mut decorations = IndexDecorations {
            inline_hints: vec![hint(5, MarkerGravity::Left), hint(5, MarkerGravity::Right)],
            ..Default::default()
        };

        // One byte inserted at exactly byte 5 — the anchor of both hints.
        decorations.shift_for_edit(5, 0, 1);

        assert_eq!(
            decorations.inline_hints[0].anchor, 5,
            "a left-gravity hint stays put, as its marker does",
        );
        assert_eq!(
            decorations.inline_hints[1].anchor, 6,
            "a right-gravity hint is pushed along, as its marker is",
        );

        // A deletion covering the anchor collapses both onto its start,
        // gravity being an insertion-time rule only.
        let mut decorations = IndexDecorations {
            inline_hints: vec![hint(7, MarkerGravity::Left), hint(7, MarkerGravity::Right)],
            ..Default::default()
        };
        decorations.shift_for_edit(5, 4, 0);
        assert_eq!(decorations.inline_hints[0].anchor, 5);
        assert_eq!(decorations.inline_hints[1].anchor, 5);
    }
    use crate::model::filesystem::StdFileSystem;
    use crate::state::EditorState;
    use std::sync::Arc;

    fn test_fs() -> Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> {
        Arc::new(StdFileSystem)
    }

    fn geometry(width: usize) -> WrapIndexGeometry {
        WrapIndexGeometry {
            fold_signature: 0,
            rule: WrapRule::Word {
                content_width: width,
                gutter_width: 0,
                hanging_indent: false,
                tab_size: 4,
            },
            view_mode: CacheViewMode::Source,
        }
    }

    fn inputs(buffer_version: u64) -> crate::view::line_wrap_cache::PipelineInputs {
        crate::view::line_wrap_cache::PipelineInputs {
            buffer: buffer_version,
            ..Default::default()
        }
    }

    fn built(buffer: &mut Buffer, width: usize) -> WrapIndex {
        let mut index = WrapIndex::default();
        index.ensure_built(
            buffer,
            geometry(width),
            inputs(0),
            LineEnding::LF,
            &IndexDecorations::default(),
        );
        index
    }

    fn structure(index: &WrapIndex) -> Vec<Vec<u32>> {
        index.lines().iter().map(|l| l.row_starts.clone()).collect()
    }

    fn long_line(words: usize) -> String {
        (0..words)
            .map(|i| format!("w{i}"))
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// Apply an edit to the buffer and repair the index, the way the render
    /// path will.
    fn edit(buffer: &mut Buffer, index: &mut WrapIndex, start: usize, removed: usize, text: &str) {
        let line_before = buffer.get_line_number(start);
        let line_start_before = buffer.line_start_offset(line_before).unwrap_or(0);
        let line_end_before = buffer.get_line_number(start + removed);
        if removed > 0 {
            buffer.delete(start..start + removed);
        }
        if !text.is_empty() {
            buffer.insert(start, text);
        }
        index.damage_bytes(
            buffer,
            EditDamage {
                start,
                removed,
                inserted: text.len(),
                line_before,
                line_start_before,
                line_end_before,
            },
            LineEnding::LF,
            inputs(0),
        );
    }

    /// A repair must leave the index *usable*, not merely correct.
    ///
    /// The inputs include `buffer.version()`, so every edit changes them. For
    /// one release `damage_bytes` updated the rows and left the version stale,
    /// so the next `ensure_built` found the index out of date and rebuilt the
    /// whole buffer — the repair ran and was thrown away, ~26% of a keystroke
    /// doing the same work twice.
    ///
    /// Nothing caught it: `repair_equals_rebuild` compares a repaired index
    /// against a rebuilt one, which is exactly what kept happening. Equality was
    /// never the property at risk. This asserts the one that was.
    #[test]
    fn a_repair_leaves_the_index_current() {
        let text = long_line(200);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        let geom = geometry(20);

        let start = buffer.len() / 2;
        let line_before = buffer.get_line_number(start);
        let line_start_before = buffer.line_start_offset(line_before).unwrap_or(0);
        buffer.insert(start, "x");
        let after = inputs(buffer.version());
        assert!(
            !index.is_built_for(&geom, after),
            "precondition: the edit must have staled the version"
        );

        index.damage_bytes(
            &mut buffer,
            EditDamage {
                start,
                removed: 0,
                inserted: 1,
                line_before,
                line_start_before,
                line_end_before: line_before,
            },
            LineEnding::LF,
            after,
        );

        assert!(
            index.is_built_for(&geom, after),
            "the repair left the index stale, so the next render rebuilds and \
             the repair was wasted"
        );
    }

    /// Build (or refresh) the index the renderer would use for `geometry` —
    /// the same call sequence as `render_buffer`, so tests exercise the
    /// production path rather than a shortcut.
    fn build_index(state: &mut EditorState, geometry: WrapIndexGeometry) {
        let decorations = state.index_decorations(geometry.view_mode, Vec::new(), &[]);
        let inputs = state.pipeline_inputs();
        let line_ending = state.buffer.line_ending();
        let index = state.wrap_indices.entry(geometry);
        index.ensure_built(
            &mut state.buffer,
            geometry,
            inputs,
            line_ending,
            &decorations,
        );
    }

    /// An index built from scratch against the state's *live* decorations —
    /// the oracle for what a maintained index must agree with.
    fn fresh_index(state: &mut EditorState, geometry: WrapIndexGeometry) -> WrapIndex {
        let decorations = state.index_decorations(geometry.view_mode, Vec::new(), &[]);
        let inputs = state.pipeline_inputs();
        let line_ending = state.buffer.line_ending();
        let mut index = WrapIndex::default();
        index.ensure_built(
            &mut state.buffer,
            geometry,
            inputs,
            line_ending,
            &decorations,
        );
        index
    }

    /// A build with `decorations` from scratch, for comparing repairs against.
    fn built_with(buffer: &mut Buffer, width: usize, decorations: &IndexDecorations) -> WrapIndex {
        let mut index = WrapIndex::default();
        index.ensure_built(
            buffer,
            geometry(width),
            inputs(0),
            LineEnding::LF,
            decorations,
        );
        index
    }

    /// Prose that wraps at the test width, so decorations move real row
    /// boundaries.
    fn paragraphs(lines: usize) -> String {
        (0..lines)
            .map(|i| long_line(12 + (i % 5)))
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// The cost contract: a decoration change costs the lines it touched, and
    /// the answer is still what a from-scratch build would say. This is what
    /// turned a first scroll through a plugin-decorated file from
    /// O(frames x buffer) into O(frames x batch).
    #[test]
    fn a_decoration_change_costs_the_lines_it_touched() {
        let text = paragraphs(60);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        let before = index.stats();

        // A plugin batch decorates a handful of lines mid-document: a soft
        // break, a conceal, and a virtual line, all in lines 30..33.
        let l30 = buffer.line_start_offset(30).unwrap();
        let l31 = buffer.line_start_offset(31).unwrap();
        let l32 = buffer.line_start_offset(32).unwrap();
        let decorations = IndexDecorations {
            soft_breaks: vec![SoftBreakRender::plain(l30 + 10, 2)],
            conceals: vec![(l31 + 2..l31 + 8, Some("*".to_string()))],
            virtual_lines: vec![l32],
            ..Default::default()
        };
        let bumped = crate::view::line_wrap_cache::PipelineInputs {
            conceals: 1,
            soft_breaks: 1,
            virtual_text: 1,
            ..inputs(0)
        };
        index.ensure_built(
            &mut buffer,
            geometry(20),
            bumped,
            LineEnding::LF,
            &decorations,
        );

        let after = index.stats();
        let laid_out = (after.lines_built - before.lines_built)
            + (after.lines_repaired - before.lines_repaired);
        assert!(
            laid_out <= 6,
            "decorating three lines should lay out a handful of lines, not \
             {laid_out} (the document is {} lines)",
            index.lines().len(),
        );
        assert!(
            index.is_built_for(&geometry(20), bumped),
            "the index must be current afterwards, or the next frame pays again"
        );

        let fresh = built_with(&mut buffer, 20, &decorations);
        assert_eq!(structure(&index), structure(&fresh));
        assert_eq!(index.total_rows(), fresh.total_rows());
    }

    /// Removing decorations is damage too: the diff sees entries present only
    /// in the *old* snapshot and repairs their lines back to plain layout.
    #[test]
    fn decoration_removal_repairs_back_to_plain_layout() {
        let text = paragraphs(40);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let l20 = buffer.line_start_offset(20).unwrap();
        let decorated = IndexDecorations {
            soft_breaks: vec![SoftBreakRender::plain(l20 + 8, 0)],
            ..Default::default()
        };
        let mut index = built_with(&mut buffer, 20, &decorated);
        let plain = built(&mut buffer, 20);
        assert_ne!(
            index.total_rows(),
            plain.total_rows(),
            "the soft break added a row"
        );

        let bumped = crate::view::line_wrap_cache::PipelineInputs {
            soft_breaks: 1,
            ..inputs(0)
        };
        index.ensure_built(
            &mut buffer,
            geometry(20),
            bumped,
            LineEnding::LF,
            &IndexDecorations::default(),
        );
        assert_eq!(index.total_rows(), plain.total_rows());
        assert_eq!(structure(&index), structure(&plain));
    }

    /// A version bump with no actual decoration change — plugins republish
    /// identical state all the time — adopts the new version for free instead
    /// of rebuilding anything.
    #[test]
    fn no_op_decoration_bump_repairs_zero_lines() {
        let text = paragraphs(30);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        let before = index.stats();

        let bumped = crate::view::line_wrap_cache::PipelineInputs {
            conceals: 7,
            ..inputs(0)
        };
        index.ensure_built(
            &mut buffer,
            geometry(20),
            bumped,
            LineEnding::LF,
            &IndexDecorations::default(),
        );
        let after = index.stats();
        let laid_out = (after.lines_built - before.lines_built)
            + (after.lines_repaired - before.lines_repaired);
        assert_eq!(laid_out, 0, "identical snapshots must cost no layout work");
        assert!(
            index.is_built_for(&geometry(20), bumped),
            "and the bump must still be adopted, or every later frame re-diffs"
        );
    }

    /// A conceal whose range spans a line break must not corrupt the line
    /// below it.
    ///
    /// Repair resumes a line from a row start — for the first row, the line's
    /// own start byte. That byte can sit *inside* a conceal range, because a
    /// conceal is free to span the newline (markdown_compose joins a wrapped
    /// paragraph's source lines exactly that way). The stream for such a line
    /// opens with the conceal's replacement text, anchored at the range's
    /// start, which is on the line above.
    ///
    /// The resume then tried to take "the rest" of that token by subtracting
    /// source bytes — `text[byte - source_offset..]` — but a replacement's
    /// glyphs are not the bytes it hides, and the cut landed inside the `─`,
    /// panicking the editor on a keystroke.
    #[test]
    fn an_edit_below_a_conceal_that_spans_a_line_break_does_not_panic() {
        use crate::model::cursor::Cursors;
        use crate::model::event::Event;
        use fresh_core::overlay::OverlayNamespace;

        let text = "aaaa\nbbbb\n";
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        let cursor_id = cursors.primary_id();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.to_string().into(),
                cursor_id,
            },
        );

        // `aaa[a\nb]bbb`: the range covers the newline, so the second line's
        // stream opens with the replacement anchored two bytes before it.
        let ns = OverlayNamespace::from_string("test".to_string());
        state
            .conceals
            .add(&mut state.marker_list, ns, 3..7, Some("─".to_string()));

        let geom = geometry(20);
        build_index(&mut state, geom);

        // Type on the concealed line — the keystroke that crashed.
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 8,
                text: "x".to_string().into(),
                cursor_id,
            },
        );
        build_index(&mut state, geom);

        let maintained = state
            .wrap_indices
            .get(&geom)
            .map(|i| (structure(i), i.total_rows()))
            .expect("index present");
        let fresh = fresh_index(&mut state, geom);
        assert_eq!(
            maintained.0,
            structure(&fresh),
            "maintained index disagrees with a fresh build"
        );
        assert_eq!(maintained.1, fresh.total_rows());
    }

    /// A row that opens with a decoration's spill-over is not a resync point.
    ///
    /// Repair rewraps forward from the damaged row and stops as soon as a new
    /// row boundary lands on an old one — same start byte once shifted by the
    /// edit's delta, same carry — then splices the old tail. That claim rests
    /// on the pair *identifying* the row, which holds only for a row a layout
    /// can be resumed at: one that opens with the source token at its own start
    /// byte.
    ///
    /// A conceal replacement wider than the width left on its row leaves its
    /// tail at the head of the next row, and that row's recorded start is the
    /// first source byte it *contains*, several columns in. Two such rows can
    /// share a start byte and a carry while running out of width at different
    /// bytes — so the spliced tail was three bytes off, and every row start
    /// after it in the line was wrong.
    #[test]
    fn a_row_opening_with_a_decoration_spill_is_not_a_resync_point() {
        use crate::model::cursor::Cursors;
        use crate::model::event::Event;
        use fresh_core::overlay::OverlayNamespace;

        let text = format!(
            "{}\n{}\n{}\n",
            "a".repeat(60),
            "b".repeat(60),
            "c".repeat(60)
        );
        let mut state = EditorState::new(
            80,
            24,
            crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
            test_fs(),
        );
        let mut cursors = Cursors::new();
        let cursor_id = cursors.primary_id();
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 0,
                text: text.clone().into(),
                cursor_id,
            },
        );

        // Two conceals on the third line, each hiding source bytes behind a
        // four-column rule. The second one's replacement is what spills.
        let ns = OverlayNamespace::from_string("test".to_string());
        for range in [126..133, 148..152] {
            state.conceals.add(
                &mut state.marker_list,
                ns.clone(),
                range,
                Some("────".to_string()),
            );
        }

        let geom = geometry(20);
        build_index(&mut state, geom);

        // Type at the second conceal's start: it rides forward with the text,
        // and the row after it now opens with the tail of its replacement.
        state.apply(
            &mut cursors,
            &Event::Insert {
                position: 148,
                text: "xxx".to_string().into(),
                cursor_id,
            },
        );
        build_index(&mut state, geom);

        let maintained = state
            .wrap_indices
            .get(&geom)
            .map(|i| (structure(i), i.total_rows()))
            .expect("index present");
        let fresh = fresh_index(&mut state, geom);
        assert_eq!(
            maintained.0,
            structure(&fresh),
            "the spliced tail must be what a fresh build lays out"
        );
        assert_eq!(maintained.1, fresh.total_rows());
    }

    /// The same spec as `a_maintained_index_answers_like_a_fresh_build`, swept
    /// over generated conceal sets and edit sequences instead of hand-picked
    /// ones.
    ///
    /// Conceals are where maintenance is hardest: their replacements are not
    /// the bytes they hide, they can span a line break, they can overlap, and
    /// they ride the edit like any other marker. Both bugs this net was written
    /// for were invisible to the hand-written cases — one panicked the editor
    /// on a keystroke (a resume cutting a replacement at a source byte), the
    /// other spliced a tail three bytes off (a resync onto a row that opens
    /// with a replacement's spill-over).
    ///
    /// Deterministic: the generator is a fixed-seed LCG, so a failure names the
    /// seed and reproduces exactly.
    #[test]
    fn a_maintained_index_answers_like_a_fresh_build_under_conceals() {
        use crate::model::cursor::Cursors;
        use crate::model::event::Event;
        use fresh_core::overlay::OverlayNamespace;

        const WIDTH: usize = 20;
        const LINE: usize = 60;

        fn rand(state: &mut u64) -> usize {
            *state = state
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (*state >> 33) as usize
        }

        let text = format!(
            "{}\n{}\n{}\n",
            "a".repeat(LINE),
            "b".repeat(LINE),
            "c".repeat(LINE)
        );

        for seed in 0..500u64 {
            let mut rng = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15).wrapping_add(12345);
            let mut state = EditorState::new(
                80,
                24,
                crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
                test_fs(),
            );
            let mut cursors = Cursors::new();
            let cursor_id = cursors.primary_id();
            state.apply(
                &mut cursors,
                &Event::Insert {
                    position: 0,
                    text: text.clone().into(),
                    cursor_id,
                },
            );

            // Multi-byte replacements on purpose: a byte-indexed cut into one
            // is what panicked, and a single-byte glyph would have hidden it.
            let ns = OverlayNamespace::from_string("test".to_string());
            let mut conceals = Vec::new();
            for _ in 0..(1 + rand(&mut rng) % 4) {
                let start = rand(&mut rng) % (text.len() - 8);
                let end = start + 1 + rand(&mut rng) % 8;
                let replacement = match rand(&mut rng) % 3 {
                    0 => None,
                    n => Some("─".repeat(n * (1 + rand(&mut rng) % 3))),
                };
                conceals.push((start..end, replacement.clone()));
                state
                    .conceals
                    .add(&mut state.marker_list, ns.clone(), start..end, replacement);
            }

            let geom = geometry(WIDTH);
            build_index(&mut state, geom);

            let mut edits = Vec::new();
            for _ in 0..4 {
                let len = state.buffer.len();
                let position = rand(&mut rng) % len;
                if rand(&mut rng).is_multiple_of(2) {
                    let inserted = "x".repeat(1 + rand(&mut rng) % 4);
                    edits.push((position, 0, inserted.clone()));
                    state.apply(
                        &mut cursors,
                        &Event::Insert {
                            position,
                            text: inserted.into(),
                            cursor_id,
                        },
                    );
                } else {
                    let removed = (1 + rand(&mut rng) % 5).min(len - position);
                    let whole = state.buffer.to_string().expect("buffer is utf-8");
                    let deleted_text = whole[position..position + removed].to_string();
                    edits.push((position, removed, String::new()));
                    state.apply(
                        &mut cursors,
                        &Event::Delete {
                            range: position..position + removed,
                            deleted_text: deleted_text.into(),
                            cursor_id,
                        },
                    );
                }

                build_index(&mut state, geom);
                let maintained = state
                    .wrap_indices
                    .get(&geom)
                    .map(|i| (structure(i), i.total_rows()))
                    .expect("index present");
                let fresh = fresh_index(&mut state, geom);
                assert_eq!(
                    maintained.0,
                    structure(&fresh),
                    "seed {seed}: conceals {conceals:?}, edits {edits:?}"
                );
                assert_eq!(
                    maintained.1,
                    fresh.total_rows(),
                    "seed {seed}: conceals {conceals:?}, edits {edits:?}"
                );
            }
        }
    }

    /// **The spec, in one sentence: an index that has been maintained across
    /// edits must answer exactly as an index built from scratch right now.**
    ///
    /// Snapshots, diffs, shifting, repair channels — all of that is mechanism,
    /// and this test knows none of it. It drives a real [`EditorState`]: real
    /// decoration managers, real marker tree, the real edit path, and the same
    /// build call the renderer makes. After each edit it asks the maintained
    /// index and a fresh one the same questions, and they must agree.
    ///
    /// Edits are placed where maintenance is hardest — exactly on a
    /// decoration's start and end, inside it, and straddling it. Testing the
    /// maintenance machinery against a hand-computed expectation is what let
    /// the original bug through: the expectation was derived the same wrong
    /// way as the code, so both agreed on the wrong answer. A fresh build
    /// cannot be wrong in the same direction, because it does no maintenance
    /// at all.
    #[test]
    fn a_maintained_index_answers_like_a_fresh_build() {
        use crate::model::cursor::Cursors;
        use crate::model::event::Event;
        use fresh_core::overlay::OverlayNamespace;

        /// Narrow enough that hiding or revealing a run of text moves a row
        /// boundary — otherwise every layout compares equal and the test
        /// proves nothing.
        const WIDTH: usize = 20;
        const LINE: usize = 60;

        #[derive(Debug, Clone, Copy)]
        enum Edit {
            Insert(usize, usize),
            Delete(usize, usize),
        }

        // Three long lines; a conceal hiding a run of line 1, a soft break in
        // line 2. Byte layout is fixed so the edit positions below can be
        // written relative to the decorations.
        let text = format!(
            "{}\n{}\n{}\n",
            "a".repeat(LINE),
            "b".repeat(LINE),
            "c".repeat(LINE)
        );
        let line1 = LINE + 1;
        let line2 = 2 * (LINE + 1);
        let conceal = line1 + 10..line1 + 30;
        let soft_break = line2 + 30;

        let cases = [
            // The case that mattered: typing where a decoration is anchored.
            ("insert at conceal start", Edit::Insert(conceal.start, 40)),
            ("insert at conceal end", Edit::Insert(conceal.end, 40)),
            ("insert at soft break", Edit::Insert(soft_break, 40)),
            ("insert inside conceal", Edit::Insert(conceal.start + 5, 40)),
            ("insert before conceal", Edit::Insert(line1, 40)),
            (
                "insert one byte at conceal start",
                Edit::Insert(conceal.start, 1),
            ),
            ("delete up to conceal start", Edit::Delete(line1, 10)),
            ("delete from conceal start", Edit::Delete(conceal.start, 10)),
            (
                "delete straddling conceal end",
                Edit::Delete(conceal.end - 5, 10),
            ),
            ("delete across a line break", Edit::Delete(LINE - 3, 8)),
        ];

        for (label, edit) in cases {
            let mut state = EditorState::new(
                80,
                24,
                crate::config::LARGE_FILE_THRESHOLD_BYTES as usize,
                test_fs(),
            );
            let mut cursors = Cursors::new();
            let cursor_id = cursors.primary_id();
            state.apply(
                &mut cursors,
                &Event::Insert {
                    position: 0,
                    text: text.clone().into(),
                    cursor_id,
                },
            );

            // Decorate through the real managers, so the real markers carry
            // these positions through the edit.
            let ns = OverlayNamespace::from_string("test".to_string());
            state
                .conceals
                .add(&mut state.marker_list, ns.clone(), conceal.clone(), None);
            state
                .soft_breaks
                .add(&mut state.marker_list, ns, soft_break, 0);

            let geom = geometry(WIDTH);
            build_index(&mut state, geom);

            match edit {
                Edit::Insert(position, len) => state.apply(
                    &mut cursors,
                    &Event::Insert {
                        position,
                        text: "x".repeat(len).into(),
                        cursor_id,
                    },
                ),
                Edit::Delete(start, len) => {
                    let whole = state.buffer.to_string().expect("buffer is utf-8");
                    let deleted_text = whole[start..start + len].to_string();
                    state.apply(
                        &mut cursors,
                        &Event::Delete {
                            range: start..start + len,
                            deleted_text: deleted_text.into(),
                            cursor_id,
                        },
                    )
                }
            }

            // A render follows every edit, so run the same build call it makes
            // before reading anything back.
            build_index(&mut state, geom);
            let maintained = state
                .wrap_indices
                .get(&geom)
                .map(|i| (structure(i), i.total_rows()))
                .expect("index present");

            let fresh = fresh_index(&mut state, geom);
            assert_eq!(
                maintained.0,
                structure(&fresh),
                "{label}: maintained index disagrees with a fresh build"
            );
            assert_eq!(
                maintained.1,
                fresh.total_rows(),
                "{label}: maintained total rows disagree with a fresh build"
            );
        }
    }

    /// Damage spanning most of the document falls back to one full rebuild —
    /// Decorating every line at once stays correct and stays bounded.
    ///
    /// Which strategy the index picks to get there is its own business — the
    /// promise is that the answer is right and the work is proportional to the
    /// damage, not quadratic in it.
    #[test]
    fn a_decoration_change_touching_every_line_stays_bounded() {
        let text = paragraphs(40);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        let line_count = buffer.line_count().unwrap() as u64;
        let before = index.stats();

        let breaks: Vec<SoftBreakRender> = (0..40)
            .map(|l| SoftBreakRender::plain(buffer.line_start_offset(l).unwrap() + 3, 0))
            .collect();
        let decorations = IndexDecorations {
            soft_breaks: breaks,
            ..Default::default()
        };
        let bumped = crate::view::line_wrap_cache::PipelineInputs {
            soft_breaks: 1,
            ..inputs(0)
        };
        index.ensure_built(
            &mut buffer,
            geometry(20),
            bumped,
            LineEnding::LF,
            &decorations,
        );

        let after = index.stats();
        let laid_out = (after.lines_built - before.lines_built)
            + (after.lines_repaired - before.lines_repaired);
        assert!(
            laid_out <= line_count,
            "damaging every line should cost about one pass over the document, \
             not more: {laid_out} lines laid out for {line_count} lines"
        );

        let fresh = built_with(&mut buffer, 20, &decorations);
        assert_eq!(structure(&index), structure(&fresh));
        assert_eq!(index.total_rows(), fresh.total_rows());
    }

    /// The merge gate for incremental repair: a repaired index is
    /// indistinguishable from one built from scratch.
    #[test]
    fn repair_equals_rebuild() {
        // A line of text, and the edits (position, removed, inserted) made
        // to it.
        type Case<'a> = (&'a str, &'a [(usize, usize, &'a str)]);
        let cases: &[Case] = &[
            (
                "alpha beta gamma delta epsilon",
                &[(0, 0, "x"), (10, 0, "yy"), (5, 3, "")],
            ),
            (
                "one\ntwo three four five six\nseven",
                &[(4, 0, "z"), (0, 4, ""), (8, 0, "\n")],
            ),
            (
                "aaaa bbbb cccc dddd eeee ffff",
                &[(28, 0, "!"), (14, 5, ""), (0, 0, "  ")],
            ),
        ];
        for (text, edits) in cases {
            for width in [8usize, 14, 22] {
                let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
                let mut index = built(&mut buffer, width);
                for &(start, removed, insert) in *edits {
                    if start + removed > buffer.len() {
                        continue;
                    }
                    edit(&mut buffer, &mut index, start, removed, insert);
                    let fresh = built(&mut buffer, width);
                    assert_eq!(
                        structure(&index),
                        structure(&fresh),
                        "repair diverged for {text:?} at width {width} after edit \
                         ({start}, {removed}, {insert:?})"
                    );
                }
            }
        }
    }

    /// Appending to one enormous line must not rewrap the line: the point of
    /// repairing rather than invalidating.
    #[test]
    fn appending_to_a_huge_line_repairs_locally() {
        let text = long_line(400);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        let total_before = index.total_rows();
        assert!(
            total_before > 50,
            "expected a many-row line, got {total_before}"
        );

        let end = buffer.len();
        edit(&mut buffer, &mut index, end, 0, "X");

        let fresh = built(&mut buffer, 20);
        assert_eq!(structure(&index), structure(&fresh));
        assert_eq!(index.total_rows(), fresh.total_rows());
    }

    /// A repair inside a long line that starts from a window around the edit
    /// lands where a full rebuild would, wherever in the line the edit is and
    /// whatever it does to the rows around it — including when the window runs
    /// out before the layout resyncs and the repair falls back to the tail. The
    /// line mixes words longer than a row (split by grapheme) with ordinary
    /// ones and wide characters, so edits inside and next to a split word are
    /// both covered.
    #[test]
    fn repair_inside_a_long_line_equals_rebuild() {
        let word = |i: usize| match i % 7 {
            0 => "x".repeat(37),
            3 => "\u{4e2d}\u{6587}".to_string(),
            _ => format!("w{i}"),
        };
        let text = (0..600).map(word).collect::<Vec<_>>().join(" ");
        let long_insert = "y".repeat(90);
        for width in [13usize, 20, 41] {
            let mut mirror = text.clone();
            let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
            let mut index = built(&mut buffer, width);
            let len = mirror.len();
            let edits: &[(usize, usize, &str)] = &[
                (len / 2, 0, "Z"),
                (len / 3, 4, ""),
                (len / 4, 0, " "),
                (len / 5, 1, "a much longer insertion that spans rows"),
                (len / 7, 0, &long_insert),
                (10, 0, "Q"),
            ];
            for &(at, removed, insert) in edits {
                // Land on character boundaries of the current text.
                let mut start = at.min(mirror.len());
                while !mirror.is_char_boundary(start) {
                    start -= 1;
                }
                let mut end = (start + removed).min(mirror.len());
                while !mirror.is_char_boundary(end) {
                    end += 1;
                }
                mirror.replace_range(start..end, insert);
                edit(&mut buffer, &mut index, start, end - start, insert);
                let fresh = built(&mut buffer, width);
                assert_eq!(
                    structure(&index),
                    structure(&fresh),
                    "repair diverged at width {width} after edit ({start}, {}, {insert:?})",
                    end - start
                );
            }
        }
    }

    /// Typing into the middle of a long line of prose must not read the rest
    /// of the line: the layout resyncs within a few dozen rows of the edit, so
    /// the tail past that is spliced without being tokenised (issue #3631).
    ///
    /// Not every edit resyncs — a long insertion can shift the rows after it
    /// out of phase for hundreds of rows — so this covers the edits typing
    /// makes, and the rebuild comparison above covers the rest.
    #[test]
    fn typing_mid_line_reads_only_a_window() {
        // Words of varied length, as prose has. A line of identical words wraps
        // periodically, and an insertion that shifts it out of phase never
        // lands on an old row boundary again — every repair of such a line
        // reads its tail, window or not.
        let words = [
            "the", "quick", "brown", "fox", "jumps", "over", "a", "lazy", "dog,",
        ];
        let mut seed = 7u32;
        let text = (0..20_000)
            .map(|_| {
                seed = seed.wrapping_mul(1_103_515_245).wrapping_add(12_345);
                words[(seed >> 16) as usize % words.len()]
            })
            .collect::<Vec<_>>()
            .join(" ");
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 80);
        let len = buffer.len();
        let edits: &[(usize, usize, &str)] = &[
            (len / 2, 0, "Z"),
            (len / 2, 1, ""),
            (len / 3, 0, " "),
            (len / 4, 3, ""),
            (len / 5, 0, "xy"),
            (len / 6, 0, "quick "),
        ];
        for &(start, removed, insert) in edits {
            let before = index.stats().repair_bytes_read;
            edit(&mut buffer, &mut index, start, removed, insert);
            let fresh = built(&mut buffer, 80);
            assert_eq!(structure(&index), structure(&fresh));
            // The tail from any of these edits is several thousand bytes; the
            // rows to resync in are a few dozen of 80 columns.
            let read = index.stats().repair_bytes_read - before;
            let tail = (buffer.len() - start) as u64;
            assert!(
                read * 4 < tail,
                "edit ({start}, {removed}, {insert:?}) read {read} of a {tail}-byte tail"
            );
        }
    }

    /// A line with no spaces is one token from end to end, so no window can
    /// hold a whole token of it. The repair has to notice and read the rest
    /// once — doubling windows to find the token's end read it about three
    /// times over, which made such lines slower than the whole-tail read.
    #[test]
    fn a_line_without_spaces_is_read_once() {
        let text = (0..8000)
            .map(|i| format!("\"k{i}\":{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 80);
        let start = buffer.len() / 2;
        let before = index.stats().repair_bytes_read;
        edit(&mut buffer, &mut index, start, 0, "q");
        let read = index.stats().repair_bytes_read - before;
        let fresh = built(&mut buffer, 80);
        assert_eq!(structure(&index), structure(&fresh));
        let resume_row_ahead = 80 * 4;
        let tail = (buffer.len() - start + resume_row_ahead) as u64;
        assert!(
            read < tail * 3 / 2,
            "read {read} bytes for a {tail}-byte tail"
        );
    }

    /// Editing at the *start* of a huge line resyncs: the boundaries after the
    /// edit are the old ones shifted, so the tail is spliced, not recomputed.
    #[test]
    fn editing_the_start_of_a_huge_line_resyncs() {
        let text = long_line(400);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = built(&mut buffer, 20);
        edit(&mut buffer, &mut index, 0, 0, "Z");
        let fresh = built(&mut buffer, 20);
        assert_eq!(structure(&index), structure(&fresh));
    }

    #[test]
    fn row_byte_roundtrip() {
        let text = "alpha beta gamma\n    indented continuation here\nshort";
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 12);
        for row in 0..index.total_rows() {
            let addr = index.byte_of_row(&buffer, row);
            if addr.is_virtual {
                continue;
            }
            let back = index.row_of_byte(&buffer, addr.byte);
            assert_eq!(
                index.byte_of_row(&buffer, back).byte,
                addr.byte,
                "row {row} did not round-trip"
            );
        }
    }

    #[test]
    fn row_starts_begin_at_zero_and_ascend() {
        let text = "alpha beta gamma delta\nsecond line that also wraps a bit";
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 10);
        for line in index.lines() {
            assert_eq!(line.row_starts.first(), Some(&0));
            let mut sorted = line.row_starts.clone();
            sorted.sort_unstable();
            assert_eq!(line.row_starts, sorted);
        }
    }

    #[test]
    fn total_rows_is_the_sum_over_lines() {
        let text = "alpha beta gamma delta epsilon\nzeta\n\neta theta iota";
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 11);
        let sum: u32 = index.lines().iter().map(|l| l.total_rows()).sum();
        assert_eq!(index.total_rows(), sum.max(1));
    }

    #[test]
    fn newline_insertion_and_deletion_re_tree() {
        let mut buffer = Buffer::from_bytes(b"alpha beta\ngamma".to_vec(), test_fs());
        let mut index = built(&mut buffer, 30);
        assert_eq!(index.lines().len(), 2);

        edit(&mut buffer, &mut index, 5, 0, "\n");
        assert_eq!(index.lines().len(), 3);
        assert_eq!(structure(&index), structure(&built(&mut buffer, 30)));

        edit(&mut buffer, &mut index, 5, 1, "");
        assert_eq!(index.lines().len(), 2);
        assert_eq!(structure(&index), structure(&built(&mut buffer, 30)));
    }

    #[test]
    fn fenwick_prefix_find_and_update() {
        let mut tree = Fenwick::default();
        tree.rebuild(&[3, 1, 4, 1, 5]);
        assert_eq!(tree.total(), 14);
        assert_eq!(tree.prefix(0), 0);
        assert_eq!(tree.prefix(3), 8);
        for row in 0..14u32 {
            let line = tree.find(row);
            assert!(tree.prefix(line) <= row);
            assert!(row < tree.prefix(line) + [3, 1, 4, 1, 5][line]);
        }
        tree.set(2, 4, 9);
        assert_eq!(tree.total(), 19);
    }

    /// Two views on one buffer at different widths keep separate row
    /// structures, and one edit repairs both.
    ///
    /// A single shared index would be rebuilt from scratch on every frame that
    /// alternated between the two splits, which is the thrash `WrapIndexSet`
    /// exists to prevent.
    #[test]
    fn each_geometry_keeps_its_own_rows_and_both_repair() {
        let text = long_line(200);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut set = WrapIndexSet::default();

        for width in [16usize, 40] {
            set.entry(geometry(width)).ensure_built(
                &mut buffer,
                geometry(width),
                inputs(0),
                LineEnding::LF,
                &IndexDecorations::default(),
            );
        }
        let narrow = set.get(&geometry(16)).expect("built").total_rows();
        let wide = set.get(&geometry(40)).expect("built").total_rows();
        assert!(narrow > wide, "narrower pane must need more rows");

        let start = buffer.len();
        let line_before = buffer.get_line_number(start);
        let line_start_before = buffer.line_start_offset(line_before).unwrap_or(0);
        buffer.insert(start, "X");
        let after_edit = inputs(buffer.version());
        set.damage_bytes(
            &mut buffer,
            EditDamage {
                start,
                removed: 0,
                inserted: 1,
                line_before,
                line_start_before,
                line_end_before: line_before,
            },
            LineEnding::LF,
            after_edit,
        );

        for width in [16usize, 40] {
            let repaired = set.get(&geometry(width)).expect("present");
            let fresh = built(&mut buffer, width);
            assert_eq!(
                structure(repaired),
                structure(&fresh),
                "geometry {width} diverged after the shared edit"
            );
        }
    }

    /// The set is bounded: a buffer shown in more geometries than the cap
    /// evicts the least recently used, which only costs a rebuild.
    #[test]
    fn geometry_set_is_bounded() {
        let mut set = WrapIndexSet::default();
        for width in 10..20usize {
            set.entry(geometry(width));
        }
        assert!(set.get(&geometry(19)).is_some(), "newest kept");
        assert!(set.get(&geometry(10)).is_none(), "oldest evicted");
    }

    /// The margin is the user's `scroll_offset` with wrap off too — skipping it
    /// here skips it everywhere, leaving the cursor on the window's last row.
    #[test]
    fn ensure_visible_in_rows_keeps_the_margin_with_wrap_off() {
        use crate::view::viewport::Viewport;

        // Wrap off is `Chop`, so row 9 is line 9.
        let text = (0..100)
            .map(|i| format!("line_{i}"))
            .collect::<Vec<_>>()
            .join("\n");
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let mut index = WrapIndex::default();
        let geometry = WrapIndexGeometry {
            fold_signature: 0,
            rule: WrapRule::Chop { chars: 1000 },
            view_mode: CacheViewMode::Source,
        };
        index.ensure_built(
            &mut buffer,
            geometry,
            inputs(0),
            LineEnding::LF,
            &IndexDecorations::default(),
        );

        let height = 10usize;
        let mut viewport = Viewport::new(20, height as u16);
        viewport.line_wrap_enabled = false;
        viewport.set_scroll_offset(3);
        viewport.set_top_byte(0);
        viewport.set_top_view_line_offset(0);

        // On the last row: three rows inside the margin, so the view scrolls by 3.
        let cursor_byte = buffer.line_start_offset(height - 1).unwrap();
        viewport.ensure_visible_in_rows(&index, &buffer, cursor_byte, None);

        let top_line = buffer.get_line_number(viewport.top_byte());
        assert_eq!(
            top_line, 3,
            "wrap-off placement must keep `scroll_offset` rows below the cursor: \
             expected top line 3, got {top_line}"
        );
        assert_eq!(viewport.top_view_line_offset(), 0);
    }

    /// Row-space `ensure_visible` matches the Python model's rule exactly
    /// (`tests/wrap_model/wrap_model/viewport.py::Viewport.ensure_visible`):
    /// scroll the minimum that puts the cursor's row inside the margin, clamped
    /// to the document.
    #[test]
    fn ensure_visible_in_rows_matches_the_model() {
        use crate::view::viewport::Viewport;

        let text = long_line(300);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 20);
        let total = index.total_rows() as usize;

        let height = 10usize;
        let mut viewport = Viewport::new(20, height as u16);
        viewport.line_wrap_enabled = true;
        let visible = viewport.visible_line_count();

        for cursor_row in (0..total).step_by(7) {
            let cursor_byte = index.byte_of_row(&buffer, cursor_row as u32).byte;
            viewport.set_top_byte(0);
            viewport.set_top_view_line_offset(0);
            viewport.ensure_visible_in_rows(&index, &buffer, cursor_byte, None);

            let top_line = buffer.get_line_number(viewport.top_byte());
            let top_row = index.line_first_row(top_line) as usize + viewport.top_view_line_offset();
            let actual_cursor_row = index.row_of_byte(&buffer, cursor_byte) as usize;
            assert!(
                (top_row..top_row + visible).contains(&actual_cursor_row),
                "cursor row {actual_cursor_row} not visible in [{top_row}, {})",
                top_row + visible
            );
            assert!(
                top_row <= total.saturating_sub(visible),
                "scrolled past the end: top {top_row} of {total}"
            );
        }
    }

    /// Deciding the scroll costs no row building — the property that collapses
    /// the frame's build-scroll-rebuild cycle.
    #[test]
    fn ensure_visible_in_rows_needs_no_rows_built() {
        use crate::view::viewport::Viewport;

        let text = long_line(300);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 20);
        let last_row = index.total_rows() - 1;
        let cursor_byte = index.byte_of_row(&buffer, last_row).byte;

        let mut viewport = Viewport::new(20, 10);
        viewport.line_wrap_enabled = true;
        // No `ViewLine` is materialised anywhere in this call; it reads the
        // index only.
        assert!(viewport.ensure_visible_in_rows(&index, &buffer, cursor_byte, None));
        assert!(viewport.top_view_line_offset() > 0 || viewport.top_byte() > 0);
    }

    /// Wheel scrolling is arithmetic: it moves by whole rows, stays clamped,
    /// and is reversible — the model's `scroll_by_rows`, and no text is read.
    #[test]
    fn scroll_visual_rows_is_arithmetic() {
        use crate::view::viewport::Viewport;

        let text = long_line(300);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 20);
        let total = index.total_rows() as usize;

        let mut viewport = Viewport::new(20, 10);
        viewport.line_wrap_enabled = true;
        let height = viewport.visible_line_count();

        let top_row = |vp: &Viewport| {
            let line = buffer.get_line_number(vp.top_byte());
            index.line_first_row(line) as usize + vp.top_view_line_offset()
        };

        viewport.scroll_visual_rows(&index, &buffer, 7);
        assert_eq!(top_row(&viewport), 7);
        viewport.scroll_visual_rows(&index, &buffer, -7);
        assert_eq!(top_row(&viewport), 0, "scrolling is reversible");

        viewport.scroll_visual_rows(&index, &buffer, 10_000);
        assert_eq!(
            top_row(&viewport),
            total.saturating_sub(height),
            "clamped to the last full page"
        );
        viewport.scroll_visual_rows(&index, &buffer, -10_000);
        assert_eq!(top_row(&viewport), 0);
    }

    /// The same-buffer scroll sync's "show the end" is decided in row space:
    /// the last full page, the row the wheel stops at, with no rows built.
    #[test]
    fn scroll_to_end_in_rows_lands_on_the_last_full_page() {
        use crate::view::viewport::Viewport;

        let text = long_line(300);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 20);
        let total = index.total_rows() as usize;

        let mut viewport = Viewport::new(20, 10);
        viewport.line_wrap_enabled = true;
        let height = viewport.visible_line_count();
        let top_row = |vp: &Viewport| {
            let line = buffer.get_line_number(vp.top_byte());
            index.line_first_row(line) as usize + vp.top_view_line_offset()
        };

        assert!(viewport.scroll_to_end_in_rows(&index, &buffer));
        assert_eq!(top_row(&viewport), total.saturating_sub(height));
        assert!(
            !viewport.scroll_to_end_in_rows(&index, &buffer),
            "already at the end: nothing moves"
        );

        // Where a wheel scroll to the bottom lands, exactly.
        let mut wheel = Viewport::new(20, 10);
        wheel.line_wrap_enabled = true;
        wheel.scroll_visual_rows(&index, &buffer, 10_000);
        assert_eq!(top_row(&wheel), top_row(&viewport));
        assert_eq!(
            (wheel.top_byte(), wheel.top_view_line_offset()),
            (viewport.top_byte(), viewport.top_view_line_offset())
        );
    }

    /// A line with no decorations is resumable at every row — the case the whole
    /// design exists for, where the renderer never has to walk back.
    #[test]
    fn plain_long_line_is_resumable_everywhere() {
        let text = long_line(120);
        let mut buffer = Buffer::from_bytes(text.as_bytes().to_vec(), test_fs());
        let index = built(&mut buffer, 20);
        for (row, resumable) in index.lines()[0].resumable.iter().enumerate() {
            assert!(*resumable, "row {row} was not resumable");
        }
        let last = index.total_rows() - 1;
        assert_eq!(index.resumable_row_at_or_before(&buffer, last), (last, 0));
    }

    /// The wrap-off shortcut must be indistinguishable from the tokenising
    /// pipeline wherever it fires. Anything it declines falls through, so
    /// only agreement matters — a shape it refuses is not a failure.
    ///
    /// The corpus is deliberately awkward: the shapes that produce tokens
    /// other than a plain run are exactly the ones a byte-range shortcut
    /// could get wrong.
    #[test]
    fn flat_matches_full_pipeline() {
        let chop = WrapRule::Chop { chars: 10_000 };
        let decorations = IndexDecorations::default();
        let bodies = [
            "plain ascii line",
            "",
            "    leading spaces",
            "trailing spaces   ",
            "\tleading tab",
            "mid\ttab\there",
            "unicode \u{e9}\u{e8}\u{ea} accents",
            "wide \u{4f60}\u{597d}\u{4e16}\u{754c}",
            "emoji \u{1f600} here",
            "   ",
            "a",
            "\u{7f}control",
            "combining e\u{301}",
            "rtl \u{5e9}\u{5dc}\u{5d5}\u{5dd}",
            "many     interior     spaces",
        ];
        // Each body as its own line, plus a final line with no newline.
        let text = format!("{}\nno trailing newline", bodies.join("\n"));
        let mut buffer = Buffer::from_str(&text, 0, test_fs());
        let line_count = buffer.line_count().unwrap_or(1).max(1);
        assert!(
            line_count > bodies.len(),
            "corpus did not produce its lines"
        );

        let mut fired = 0usize;
        for line in 0..line_count {
            let Some(flat) = try_build_line_flat(&mut buffer, line, chop, 0, &decorations) else {
                continue;
            };
            fired += 1;
            let full = build_line(&mut buffer, line, chop, LineEnding::LF, 0, &decorations);
            assert_eq!(
                format!("{:?}", flat),
                format!("{:?}", full),
                "line {line} ({:?}) disagrees between the wrap-off shortcut \
                 and the tokenising pipeline",
                buffer
                    .line_start_offset(line)
                    .zip(buffer.line_start_offset(line + 1))
                    .map(|(a, b)| text.get(a..b.min(text.len())).unwrap_or("")),
            );
        }
        // Only the shortest lines fall through. Without a floor here the
        // test would pass vacuously if the shortcut started declining
        // everything.
        assert!(
            fired * 4 >= line_count * 3,
            "the shortcut covered only {fired} of {line_count} lines, so it \
             is no longer exercising what this test claims",
        );
    }

    /// A line at or beyond the chop bound really does break, so the
    /// shortcut must decline it rather than claim a single row.
    #[test]
    fn flat_declines_lines_that_reach_the_chop_bound() {
        let chop = WrapRule::Chop { chars: 16 };
        let decorations = IndexDecorations::default();
        let text = format!("{}\nshort", "x".repeat(64));
        let mut buffer = Buffer::from_str(&text, 0, test_fs());
        assert!(
            try_build_line_flat(&mut buffer, 0, chop, 0, &decorations).is_none(),
            "the over-long line must fall through to the wrap machine",
        );
        assert!(
            try_build_line_flat(&mut buffer, 1, chop, 0, &decorations).is_some(),
            "the short line should still take the shortcut",
        );
        let full = build_line(&mut buffer, 0, chop, LineEnding::LF, 0, &decorations);
        assert!(
            full.row_starts.len() > 1,
            "the corpus line was supposed to exceed the bound and wrap",
        );
    }

    /// Soft wrap on is not this shortcut's business.
    #[test]
    fn flat_declines_when_soft_wrap_is_on() {
        let decorations = IndexDecorations::default();
        let mut buffer = Buffer::from_str("some text here", 0, test_fs());
        assert!(try_build_line_flat(
            &mut buffer,
            0,
            WrapRule::Word {
                content_width: 40,
                gutter_width: 0,
                hanging_indent: false,
                tab_size: 4,
            },
            0,
            &decorations,
        )
        .is_none());
    }
}

/// Per-buffer collection of wrap indices, one per geometry in use.
///
/// Row structure depends on the buffer's content *and* on geometry — pane
/// width, gutter, wrap flags, view mode — and those live on opposite sides of
/// the ownership split: content and decorations are per buffer, geometry is per
/// rendered view. Two splits showing the same buffer at different widths have
/// genuinely different row structures.
///
/// So the set lives with the buffer and is keyed by geometry. Each view looks up
/// its own entry; an edit damages every entry at once, because the edit is a
/// property of the buffer, not of any one view. A single shared index would
/// instead be rebuilt from scratch on every frame that alternated between two
/// splits — the thrash this shape exists to prevent.
///
/// Capped: a buffer visible in more geometries than this is vanishingly rare,
/// and the eviction only costs a rebuild.
#[derive(Debug, Default)]
pub struct WrapIndexSet {
    entries: Vec<(WrapIndexGeometry, WrapIndex)>,
}

/// Views on one buffer beyond this many distinct geometries evict the oldest.
const MAX_GEOMETRIES: usize = 4;

impl WrapIndexSet {
    /// Full-rebuild work summed over every geometry of this buffer. Evicted
    /// geometries take their counts with them, so this is a floor, not a total.
    pub fn stats(&self) -> WrapIndexStats {
        self.entries
            .iter()
            .fold(WrapIndexStats::default(), |acc, (_, i)| {
                acc.merge(i.stats())
            })
    }

    /// The index for `geometry`, creating it if this geometry is new.
    ///
    /// The returned index may need building; the caller decides whether to pay
    /// for that now (see [`WrapIndex::ensure_built`]).
    pub fn entry(&mut self, geometry: WrapIndexGeometry) -> &mut WrapIndex {
        if let Some(pos) = self.entries.iter().position(|(g, _)| *g == geometry) {
            // Move to the back so eviction drops the least recently used.
            let entry = self.entries.remove(pos);
            self.entries.push(entry);
        } else {
            if self.entries.len() >= MAX_GEOMETRIES {
                self.entries.remove(0);
            }
            self.entries.push((geometry, WrapIndex::default()));
        }
        &mut self.entries.last_mut().expect("just pushed").1
    }

    /// The index for `geometry` if it exists, without creating one.
    pub fn get(&self, geometry: &WrapIndexGeometry) -> Option<&WrapIndex> {
        self.entries
            .iter()
            .find(|(g, _)| g == geometry)
            .map(|(_, i)| i)
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// The most recently used entry.
    ///
    /// For readers that run immediately after the frame's own `entry()` call
    /// and want the geometry it just used, without rebuilding it.
    pub fn most_recent(&self) -> Option<&WrapIndex> {
        self.entries.last().map(|(_, index)| index)
    }

    /// Repair every geometry after a buffer edit.
    ///
    /// An edit changes the text all views share, so each index repairs against
    /// the same damage — cheaply, since repair is local.
    pub fn damage_bytes(
        &mut self,
        buffer: &mut Buffer,
        edit: EditDamage,
        line_ending: LineEnding,
        new_inputs: crate::view::line_wrap_cache::PipelineInputs,
    ) {
        for (_, index) in &mut self.entries {
            index.damage_bytes(buffer, edit, line_ending, new_inputs);
        }
    }

    /// Every geometry rebuilds lazily. See [`WrapIndex::damage_all`].
    pub fn damage_all(&mut self) {
        for (_, index) in &mut self.entries {
            index.damage_all();
        }
    }

    /// Drop everything — used when the buffer is replaced wholesale.
    pub fn clear(&mut self) {
        self.entries.clear();
    }
}
