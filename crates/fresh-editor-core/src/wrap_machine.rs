//! The one wrap rule.
//!
//! Where a visual row ends is decided here and nowhere else. Two drivers read
//! the result:
//!
//! - the renderer wants the token stream with `Break` tokens spliced in —
//!   `view::ui::split_rendering::transforms::apply_wrapping_transform` (in `fresh-editor`);
//! - the row index wants only the boundaries — [`WrapOutput::rows`].
//!
//! Because both read the same run, "the scrollbar disagrees with the renderer"
//! stops being a class of bug that can exist. Before this module the same
//! decision was re-implemented in `apply_wrapping_transform`,
//! `apply_grid_wrapping_transform`, `wrap_str_to_width`,
//! `count_visual_rows_for_text`, `count_visual_rows_for_text_grid`, and
//! `for_each_grid_row_start`, kept in agreement by convention plus a pair of
//! cross-checking tests.
//!
//! [`RowCarry`] is the complete resume state at a row boundary. That
//! completeness is what lets a run start at any row rather than at byte 0 of the
//! logical line — the basis for rendering a viewport deep inside a long line
//! without building everything above it, and for repairing a row index after an
//! edit instead of rebuilding it.

use crate::primitives::ansi::AnsiParser;
use crate::primitives::{ansi, display_width, visual_layout};
use fresh_core::api::{ViewTokenWire, ViewTokenWireKind};
use unicode_segmentation::UnicodeSegmentation;

use visual_layout::WRAP_MAX_LOOKBACK as MAX_LOOKBACK;

/// Minimum content width for continuation lines when hanging indent is active.
const MIN_CONTINUATION_CONTENT_WIDTH: usize = 10;

/// Stand-in for "never wrap", used when the pane is too narrow to wrap in.
const NO_WRAP: usize = usize::MAX / 4;

/// How rows end.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WrapRule {
    /// Soft wrap: word boundaries, hanging indent, gutter on the first row.
    Word {
        content_width: usize,
        gutter_width: usize,
        hanging_indent: bool,
        /// Columns per tab stop — the buffer's `tab_size`, which is what the
        /// view pipeline expands tabs to after wrapping. Measuring with any
        /// other width makes the wrap and the drawn row disagree about where
        /// a row ends and how wide a tab-indented hanging indent is (#3841).
        tab_size: usize,
    },
    /// Terminal scroll-back (fresh#2649): exact column boundaries, no gutter, no
    /// indent, ANSI-aware, parser reset per logical line.
    Grid { cols: usize },
    /// Soft wrap off: a safety chop every `chars` characters, bounding memory on
    /// a pathological line. This is the forced `Break` that `build_base_tokens`
    /// used to inject inline; owning it here means wrap-off row structure is
    /// described by the same code path as wrap-on.
    Chop { chars: usize },
}

impl WrapRule {
    pub fn available_width(&self) -> usize {
        match *self {
            WrapRule::Word {
                content_width,
                gutter_width,
                ..
            } => content_width.saturating_sub(gutter_width),
            WrapRule::Grid { cols } => cols,
            WrapRule::Chop { chars } => chars,
        }
    }

    /// Below this width the transform emits no breaks at all — a one-column pane
    /// would otherwise produce one `Break` per character.
    pub fn is_degenerate(&self) -> bool {
        matches!(self, WrapRule::Word { .. }) && self.available_width() < 2
    }

    /// Columns per tab stop under this rule. Only `Word` is configurable;
    /// terminal scroll-back keeps the terminal's fixed 8-column stops.
    fn tab_size(&self) -> usize {
        match *self {
            WrapRule::Word { tab_size, .. } => tab_size,
            _ => visual_layout::TAB_WIDTH,
        }
    }

    fn hanging_indent(&self) -> bool {
        matches!(
            self,
            WrapRule::Word {
                hanging_indent: true,
                ..
            }
        )
    }
}

/// Everything that crosses a row boundary.
///
/// Completeness argument for [`WrapRule::Word`]: tab widths restart from the
/// row's own starting column, the word-boundary lookback never reaches behind
/// the row start, and the back-up-to-prior-space path is bounded by the current
/// row — so `line_indent` and `on_continuation` are the only state a resumed run
/// needs. `Grid` additionally carries the ANSI parser state, since a split
/// escape sequence would otherwise become visible. `Chop` carries its character
/// counter.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct RowCarry {
    pub line_indent: usize,
    pub on_continuation: bool,
    pub ansi_in_escape: bool,
    pub chars_in_row: usize,
}

/// One visual row produced by a run.
#[derive(Debug, Clone, Copy)]
pub struct RowInfo {
    /// First source-bearing byte on the row — exactly what a row index stores as
    /// a row start. `None` for a row made entirely of injected content (a
    /// hanging indent with nothing after it, a soft break's newline and indent).
    pub source_byte: Option<usize>,
    /// State to resume this row with.
    pub carry: RowCarry,
    /// Index of the row's first token in [`WrapOutput::tokens`].
    pub token_start: usize,
    /// Index one past the row's last token.
    pub token_end: usize,
}

/// Result of one run.
#[derive(Debug, Default)]
pub struct WrapOutput {
    pub tokens: Vec<ViewTokenWire>,
    pub rows: Vec<RowInfo>,
}

/// Tokens of the row currently being built.
///
/// Held rather than emitted immediately because the Space-overflow path (issue
/// #1363) retroactively moves the row's trailing word onto the next row.
/// Bounded by one row's worth of tokens.
#[derive(Default)]
struct RowAccum {
    tokens: Vec<ViewTokenWire>,
    source_byte: Option<usize>,
}

impl RowAccum {
    fn push(&mut self, token: ViewTokenWire) {
        if self.source_byte.is_none() {
            self.source_byte = token.source_offset;
        }
        self.tokens.push(token);
    }
}

/// Decides row boundaries for a token stream under one [`WrapRule`].
pub struct WrapMachine {
    rule: WrapRule,
    line_indent: usize,
    on_continuation: bool,
    measuring_indent: bool,
    chars_in_row: usize,
    col: usize,
    ansi: AnsiParser,
    out: Vec<ViewTokenWire>,
    rows: Vec<RowInfo>,
    row: RowAccum,
    row_token_start: usize,
    row_carry: RowCarry,
}

impl WrapMachine {
    pub fn new(rule: WrapRule) -> Self {
        Self::resume(rule, RowCarry::default())
    }

    /// Start a run mid-line, from a previous row boundary's carry.
    pub fn resume(rule: WrapRule, carry: RowCarry) -> Self {
        let mut ansi = AnsiParser::new();
        ansi.set_in_escape(carry.ansi_in_escape);
        let mut machine = Self {
            rule,
            line_indent: carry.line_indent,
            on_continuation: carry.on_continuation,
            // A resumed run starts mid-line, so the indent has already been
            // measured; only a run starting at a logical line start measures.
            measuring_indent: rule.hanging_indent() && !carry.on_continuation,
            chars_in_row: carry.chars_in_row,
            col: if carry.on_continuation {
                carry.line_indent
            } else {
                0
            },
            ansi,
            out: Vec::new(),
            rows: Vec::new(),
            row: RowAccum::default(),
            row_token_start: 0,
            row_carry: carry,
        };
        if carry.on_continuation && carry.line_indent > 0 {
            // A continuation row opens with its hanging indent. The carry knows
            // the width, so a resumed run reconstructs it rather than needing it
            // fed back in — which is what keeps a resume addressable by a plain
            // source byte.
            machine.row.push(indent_token(carry.line_indent));
        }
        machine
    }

    /// Wrap a whole token stream in one call.
    pub fn run(tokens: Vec<ViewTokenWire>, rule: WrapRule) -> WrapOutput {
        Self::run_from(tokens, rule, RowCarry::default())
    }

    /// Wrap a token stream, resuming from `carry`.
    pub fn run_from(tokens: Vec<ViewTokenWire>, rule: WrapRule, carry: RowCarry) -> WrapOutput {
        let mut machine = Self::resume(rule, carry);
        for token in tokens {
            machine.feed(token);
        }
        machine.finish()
    }

    /// Rows sealed so far. Lets a caller stop feeding once it has enough.
    pub fn rows_so_far(&self) -> &[RowInfo] {
        &self.rows
    }

    /// Output tokens of the rows sealed so far.
    pub fn tokens_so_far(&self) -> &[ViewTokenWire] {
        &self.out
    }

    /// State to resume the row currently being built.
    pub fn carry(&self) -> RowCarry {
        RowCarry {
            line_indent: self.line_indent,
            on_continuation: self.on_continuation,
            ansi_in_escape: self.ansi.in_escape(),
            chars_in_row: self.chars_in_row,
        }
    }

    pub fn feed(&mut self, token: ViewTokenWire) {
        match self.rule {
            WrapRule::Grid { .. } => self.feed_grid(token),
            WrapRule::Chop { .. } => self.feed_chop(token),
            WrapRule::Word { .. } => self.feed_word(token),
        }
    }

    pub fn finish(mut self) -> WrapOutput {
        self.close_row(true);
        WrapOutput {
            tokens: self.out,
            rows: self.rows,
        }
    }

    // -- row bookkeeping -----------------------------------------------------

    fn close_row(&mut self, final_row: bool) {
        // A stream ending exactly at a break has already had its last row
        // recorded; don't invent an empty one.
        if final_row && self.row.tokens.is_empty() && !self.rows.is_empty() {
            return;
        }
        self.out.append(&mut self.row.tokens);
        self.rows.push(RowInfo {
            source_byte: self.row.source_byte,
            carry: self.row_carry,
            token_start: self.row_token_start,
            token_end: self.out.len(),
        });
        self.row = RowAccum::default();
        self.row_token_start = self.out.len();
        self.row_carry = self.carry();
    }

    /// End the row with a `Break`, then re-emit the hanging indent.
    fn emit_break(&mut self, with_indent: bool) {
        self.row.push(break_token());
        self.on_continuation = true;
        self.chars_in_row = 0;
        self.close_row(false);
        self.col = 0;
        if with_indent && self.line_indent > 0 {
            self.row.push(indent_token(self.line_indent));
            self.col = self.line_indent;
        }
    }

    // -- Word rule -----------------------------------------------------------

    fn feed_word(&mut self, token: ViewTokenWire) {
        let eff = if self.rule.is_degenerate() {
            NO_WRAP
        } else {
            self.rule.available_width()
        };

        match &token.kind {
            ViewTokenWireKind::Newline => {
                self.row.push(token);
                self.close_row(false);
                self.col = 0;
                self.line_indent = 0;
                self.measuring_indent = self.rule.hanging_indent();
                self.on_continuation = false;
                self.row_carry = self.carry();
            }
            ViewTokenWireKind::Break => self.emit_break(true),
            ViewTokenWireKind::Space => {
                if self.measuring_indent {
                    self.line_indent += 1;
                    self.drop_overwide_indent(eff);
                }
                if self.col + 1 > eff {
                    self.space_overflow(eff);
                }
                self.row.push(token);
                self.col += 1;
            }
            ViewTokenWireKind::BinaryByte(_) | ViewTokenWireKind::Marker(_) => {
                let w = token_cells(&token.kind);
                self.measuring_indent = false;
                // `col > line_indent` — the row has content. Without this guard a
                // `<XX>` escape (4 columns) on a pane narrower than 4 breaks at
                // column 0 and strands an empty leading row. The grid path has
                // always guarded with `col > 0`; this makes the word path agree.
                if self.col > self.line_indent && self.col + w > eff {
                    self.emit_break(true);
                }
                self.row.push(token);
                self.col += w;
            }
            ViewTokenWireKind::Text(_) => self.feed_word_text(token, eff),
        }
    }

    fn feed_word_text(&mut self, token: ViewTokenWire, eff: usize) {
        // Borrowed, not cloned: the token is only moved into the row on the
        // path that doesn't split it, by which point the borrow is dead. A
        // clone here copied every token of every row, once per frame.
        let ViewTokenWireKind::Text(text) = &token.kind else {
            return;
        };
        if self.measuring_indent {
            self.measure_indent(text, eff);
        }

        // `visual_width` walks the token's graphemes, so on a long token this
        // is the frame's second-most expensive step after the split itself.
        // It is measured from `self.col` because a tab's width depends on
        // where the run starts, so it is re-measured below only when the
        // break actually moves the column — not unconditionally.
        let mut text_w =
            visual_layout::visual_width_with_tab_size(text, self.col, self.rule.tab_size());

        // Break before a token that overflows, when either it fits on a fresh
        // row (classic word wrap) or the row already carries enough content that
        // ending here beats pushing one straggler grapheme to reach `eff`.
        //
        // `col > line_indent` rather than `col > 0`: on a continuation row
        // holding only its hanging indent, breaking would emit an identical
        // empty row and make no progress.
        let fresh_capacity = eff.saturating_sub(self.line_indent);
        let row_floor = eff.saturating_sub(MAX_LOOKBACK).max(eff / 2);
        if self.col > self.line_indent
            && self.col + text_w > eff
            && (text_w <= fresh_capacity || self.col >= row_floor)
        {
            self.emit_break(true);
            text_w =
                visual_layout::visual_width_with_tab_size(text, self.col, self.rule.tab_size());
        }

        if self.col + text_w > eff && !ansi::contains_ansi_codes(text) {
            self.split_text(&token, text, eff);
        } else {
            let width = text_w;
            self.row.push(token);
            self.col += width;
        }
    }

    /// Accumulate the logical line's leading whitespace into `line_indent`.
    fn measure_indent(&mut self, text: &str, eff: usize) {
        let mut ws_chars = 0usize;
        let mut ws_width = 0usize;
        for c in text.chars() {
            if c == ' ' {
                ws_width += 1;
                ws_chars += 1;
            } else if c == '\t' {
                let col = self.line_indent + ws_width;
                ws_width += visual_layout::tab_expansion_width_with(col, self.rule.tab_size());
                ws_chars += 1;
            } else {
                break;
            }
        }
        self.line_indent += ws_width;
        if ws_chars != text.chars().count() {
            self.measuring_indent = false;
        }
        self.drop_overwide_indent(eff);
    }

    /// Give up the hanging indent when the leading whitespace measured so far
    /// would leave a continuation row unusably narrow — the clamp that also
    /// guarantees the split loop makes progress.
    ///
    /// The line then has no hanging indent at all, so measuring stops too.
    /// Measuring on counted the rest of the whitespace from zero, giving an
    /// arbitrary indent, and one that could change between rows: 20 tabs at
    /// `tab_size` 8 in a 94-column pane hung the row the whitespace wrapped
    /// onto at 8 and the rows after it at 72; 30 spaces in a 32-column pane
    /// hung them at 7. Whitespace wider than the row still wraps, as it is
    /// drawn at its full width.
    fn drop_overwide_indent(&mut self, eff: usize) {
        if self.line_indent + MIN_CONTINUATION_CONTENT_WIDTH > eff {
            self.line_indent = 0;
            self.measuring_indent = false;
        }
    }

    /// Grapheme-split a token too wide for the current row.
    ///
    /// Each chunk prefers to end at a UAX #29 word boundary within the lookback
    /// window, falling back to the hard column cap so progress is guaranteed.
    fn split_text(&mut self, token: &ViewTokenWire, text: &str, eff: usize) {
        let graphemes: Vec<(usize, &str)> = text.grapheme_indices(true).collect();
        let word_bounds: Vec<usize> = text.split_word_bound_indices().map(|(b, _)| b).collect();
        let mut wb_lo = 0usize;
        let mut idx = 0usize;

        while idx < graphemes.len() {
            let remaining = eff.saturating_sub(self.col);
            if remaining == 0 {
                self.emit_break(true);
                continue;
            }

            let row_has_content = self.col > self.line_indent;
            let mut chunk_w = 0usize;
            let mut chunk_n = 0usize;
            let mut col = self.col;
            for &(_, g) in &graphemes[idx..] {
                let gw = grapheme_width(g, col, self.rule.tab_size());
                // `chunk_n > 0 || row_has_content`: the pre-existing guard was
                // `chunk_n > 0` alone, which let a chunk's first cluster through
                // even when it did not fit — a double-width glyph with one
                // column left overflowed the row and the renderer clipped it.
                if chunk_w + gw > remaining && (chunk_n > 0 || row_has_content) {
                    break;
                }
                chunk_w += gw;
                chunk_n += 1;
                col += gw;
            }

            if chunk_n == 0 {
                // Nothing fits in what is left of the row. End the row; force a
                // cluster only when the row is empty, i.e. the cluster is wider
                // than an entire row and has nowhere else to go.
                if row_has_content {
                    self.emit_break(true);
                    continue;
                }
                chunk_n = 1;
                chunk_w = grapheme_width(graphemes[idx].1, self.col, self.rule.tab_size());
            }

            let mut force_break = false;
            if chunk_n > 1 {
                if let Some(shrunk) = self.prefer_word_boundary(
                    &graphemes,
                    &word_bounds,
                    &mut wb_lo,
                    idx,
                    chunk_n,
                    eff,
                    text,
                ) {
                    chunk_n = shrunk;
                    let mut col = self.col;
                    chunk_w = 0;
                    for &(_, g) in &graphemes[idx..idx + chunk_n] {
                        let w = grapheme_width(g, col, self.rule.tab_size());
                        chunk_w += w;
                        col += w;
                    }
                    force_break = true;
                }
            }

            let start_byte = graphemes[idx].0;
            let end_byte = if idx + chunk_n < graphemes.len() {
                graphemes[idx + chunk_n].0
            } else {
                text.len()
            };
            self.row.push(ViewTokenWire {
                source_offset: token.source_offset.map(|b| b + start_byte),
                kind: ViewTokenWireKind::Text(text[start_byte..end_byte].to_string()),
                style: token.style.clone(),
            });
            self.col += chunk_w;
            idx += chunk_n;

            // Break only when the boundary preference demands it. Breaking
            // eagerly on `col >= eff` here — as the pre-existing code did — is
            // not what the non-split path does, so a row filled exactly by a
            // split ended immediately while one filled exactly by a whole token
            // did not, and a trailing newline landed on a different row in the
            // two cases. That asymmetry also breaks resume.
            if force_break {
                self.emit_break(true);
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn prefer_word_boundary(
        &self,
        graphemes: &[(usize, &str)],
        word_bounds: &[usize],
        wb_lo: &mut usize,
        idx: usize,
        chunk_n: usize,
        eff: usize,
        text: &str,
    ) -> Option<usize> {
        let slice_start = graphemes[idx].0;
        let slice_end_hard = if idx + chunk_n < graphemes.len() {
            graphemes[idx + chunk_n].0
        } else {
            text.len()
        };
        let row_floor = eff.saturating_sub(MAX_LOOKBACK).max(eff / 2);
        let floor_from_cursor = row_floor.saturating_sub(self.col);
        let floor_byte = if floor_from_cursor < chunk_n {
            graphemes[idx + floor_from_cursor].0
        } else {
            slice_end_hard
        };

        // Walk the precomputed boundary list as a monotonic cursor: amortised
        // O(1) per chunk, so a single very long token stays O(n) overall.
        while *wb_lo < word_bounds.len() && word_bounds[*wb_lo] <= slice_start {
            *wb_lo += 1;
        }
        let mut wb_hi = *wb_lo;
        while wb_hi < word_bounds.len() && word_bounds[wb_hi] <= slice_end_hard {
            wb_hi += 1;
        }
        let mut best = word_bounds[*wb_lo..wb_hi]
            .iter()
            .rev()
            .copied()
            .find(|&b| b >= floor_byte);
        // The text end counts as a virtual boundary, so a chunk ending exactly
        // there isn't shrunk to an earlier one (which would leak characters onto
        // the next row).
        let end_byte = text.len();
        if end_byte > slice_start && end_byte >= floor_byte && end_byte <= slice_end_hard {
            best = Some(match best {
                Some(b) => b.max(end_byte),
                None => end_byte,
            });
        }

        let target = best?;
        let new_count = graphemes[idx..].iter().position(|(b, _)| *b == target)?;
        (new_count > 0 && new_count < chunk_n).then_some(new_count)
    }

    /// Issue #1363: back up over the trailing word instead of stranding a space.
    fn space_overflow(&mut self, eff: usize) {
        let Some((tail_start, tail_width)) = self.back_up_plan(eff) else {
            self.emit_break(true);
            return;
        };
        let tail: Vec<ViewTokenWire> = self.row.tokens.split_off(tail_start);
        // The cached source byte may have belonged to the tail.
        self.row.source_byte = self.row.tokens.iter().find_map(|t| t.source_offset);
        self.emit_break(true);
        for token in tail {
            self.row.push(token);
        }
        self.col += tail_width;
    }

    fn back_up_plan(&self, eff: usize) -> Option<(usize, usize)> {
        let toks = &self.row.tokens;
        let mut space_idx = None;
        for (i, t) in toks.iter().enumerate().rev() {
            match t.kind {
                ViewTokenWireKind::Break | ViewTokenWireKind::Newline => return None,
                ViewTokenWireKind::Space => {
                    space_idx = Some(i);
                    break;
                }
                _ => continue,
            }
        }
        let space_idx = space_idx?;
        let tail_start = space_idx + 1;
        if tail_start >= toks.len() {
            return None;
        }
        // Backing up must not leave a row consisting solely of a Space.
        if !toks[..space_idx]
            .iter()
            .any(|t| !matches!(t.kind, ViewTokenWireKind::Space))
        {
            return None;
        }
        let mut col = self.line_indent;
        for t in &toks[tail_start..] {
            match &t.kind {
                ViewTokenWireKind::Text(s) => {
                    col += visual_layout::visual_width_with_tab_size(s, col, self.rule.tab_size())
                }
                ViewTokenWireKind::Space => col += 1,
                ViewTokenWireKind::BinaryByte(_) => col += 4,
                ViewTokenWireKind::Marker(m) => col += m.chars().count(),
                _ => return None,
            }
        }
        let tail_width = col.saturating_sub(self.line_indent);
        (self.line_indent + tail_width <= eff).then_some((tail_start, tail_width))
    }

    // -- Grid rule -----------------------------------------------------------

    fn feed_grid(&mut self, token: ViewTokenWire) {
        let cols = self.rule.available_width();
        if cols == 0 {
            self.row.push(token);
            return;
        }
        match &token.kind {
            ViewTokenWireKind::Newline => {
                self.row.push(token);
                self.close_row(false);
                self.col = 0;
                // Escapes never span logical lines in captured scroll-back.
                self.ansi.reset();
                self.row_carry = self.carry();
            }
            ViewTokenWireKind::Break => {
                self.row.push(token);
                self.close_row(false);
                self.col = 0;
            }
            ViewTokenWireKind::Space => {
                if self.col > 0 && self.col + 1 > cols {
                    self.emit_break(false);
                }
                self.row.push(token);
                self.col += 1;
            }
            ViewTokenWireKind::BinaryByte(_) | ViewTokenWireKind::Marker(_) => {
                let w = token_cells(&token.kind);
                if self.col > 0 && self.col + w > cols {
                    self.emit_break(false);
                }
                self.row.push(token);
                self.col += w;
            }
            ViewTokenWireKind::Text(_) => self.feed_grid_text(token, cols),
        }
    }

    fn feed_grid_text(&mut self, token: ViewTokenWire, cols: usize) {
        let text = match &token.kind {
            ViewTokenWireKind::Text(s) => s.clone(),
            _ => return,
        };
        let mut seg_start = 0usize;
        for (byte_offset, grapheme) in text.grapheme_indices(true) {
            let mut chars = grapheme.chars();
            let first = chars.next().unwrap_or('\0');
            if self.ansi.parse_char(first).is_none() {
                for ch in chars {
                    let _ = self.ansi.parse_char(ch);
                }
                continue;
            }
            let mut width = grapheme_width(grapheme, self.col, self.rule.tab_size());
            if self.col > 0 && self.col + width > cols {
                if byte_offset > seg_start {
                    self.row.push(ViewTokenWire {
                        source_offset: token.source_offset.map(|s| s + seg_start),
                        kind: ViewTokenWireKind::Text(text[seg_start..byte_offset].to_string()),
                        style: token.style.clone(),
                    });
                    seg_start = byte_offset;
                }
                self.emit_break(false);
                // A tab's width depends on the column it starts at, so it must
                // be re-measured once the break moves it to column 0. Measuring
                // before the break and applying after it — as the pre-existing
                // grid path did — has the wrap and the renderer disagreeing
                // about that tab's width.
                width = grapheme_width(grapheme, self.col, self.rule.tab_size());
            }
            self.col += width;
        }
        if seg_start == 0 {
            self.row.push(token);
        } else if seg_start < text.len() {
            self.row.push(ViewTokenWire {
                source_offset: token.source_offset.map(|s| s + seg_start),
                kind: ViewTokenWireKind::Text(text[seg_start..].to_string()),
                style: token.style,
            });
        }
    }

    // -- Chop rule -----------------------------------------------------------

    fn feed_chop(&mut self, token: ViewTokenWire) {
        let limit = self.rule.available_width();
        match &token.kind {
            ViewTokenWireKind::Newline => {
                self.row.push(token);
                self.close_row(false);
                self.chars_in_row = 0;
                self.row_carry = self.carry();
            }
            ViewTokenWireKind::Break => {
                self.row.push(token);
                self.close_row(false);
                self.chars_in_row = 0;
            }
            ViewTokenWireKind::Text(_) => self.feed_chop_text(token, limit),
            _ => {
                if self.chars_in_row >= limit {
                    self.emit_break(false);
                }
                self.row.push(token);
                self.chars_in_row += 1;
            }
        }
    }

    fn feed_chop_text(&mut self, token: ViewTokenWire, limit: usize) {
        let text = match &token.kind {
            ViewTokenWireKind::Text(s) => s.clone(),
            _ => return,
        };
        let mut buf = String::new();
        let mut buf_start = 0usize;
        let mut emitted = 0usize;
        for ch in text.chars() {
            if self.chars_in_row >= limit {
                if !buf.is_empty() {
                    self.row.push(ViewTokenWire {
                        source_offset: token.source_offset.map(|s| s + buf_start),
                        kind: ViewTokenWireKind::Text(std::mem::take(&mut buf)),
                        style: token.style.clone(),
                    });
                }
                self.emit_break(false);
                buf_start = emitted;
            }
            buf.push(ch);
            emitted += ch.len_utf8();
            self.chars_in_row += 1;
        }
        if !buf.is_empty() {
            self.row.push(ViewTokenWire {
                source_offset: token.source_offset.map(|s| s + buf_start),
                kind: ViewTokenWireKind::Text(buf),
                style: token.style,
            });
        }
    }
}

fn break_token() -> ViewTokenWire {
    ViewTokenWire {
        source_offset: None,
        kind: ViewTokenWireKind::Break,
        style: None,
    }
}

fn indent_token(width: usize) -> ViewTokenWire {
    ViewTokenWire {
        source_offset: None,
        kind: ViewTokenWireKind::Text(" ".repeat(width)),
        style: None,
    }
}

fn grapheme_width(grapheme: &str, col: usize, tab_size: usize) -> usize {
    if grapheme == "\t" {
        visual_layout::tab_expansion_width_with(col, tab_size)
    } else {
        display_width::str_width(grapheme)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text(s: &str, offset: usize) -> ViewTokenWire {
        ViewTokenWire {
            source_offset: Some(offset),
            kind: ViewTokenWireKind::Text(s.to_string()),
            style: None,
        }
    }

    fn space(offset: usize) -> ViewTokenWire {
        ViewTokenWire {
            source_offset: Some(offset),
            kind: ViewTokenWireKind::Space,
            style: None,
        }
    }

    /// Tokenize `s` the way `build_base_tokens` does: words coalesced, spaces
    /// separate. The `Space` tokens matter — the back-up path only fires on them.
    fn tokenize(s: &str) -> Vec<ViewTokenWire> {
        let mut out = Vec::new();
        let mut word = String::new();
        let mut word_start = 0usize;
        for (i, ch) in s.char_indices() {
            if ch == ' ' {
                if !word.is_empty() {
                    out.push(text(&std::mem::take(&mut word), word_start));
                }
                out.push(space(i));
            } else {
                if word.is_empty() {
                    word_start = i;
                }
                word.push(ch);
            }
        }
        if !word.is_empty() {
            out.push(text(&word, word_start));
        }
        out
    }

    /// Sub-stream starting at `byte`, splitting a `Text` token if needed —
    /// what a resumed run is fed.
    fn tokens_from(tokens: &[ViewTokenWire], byte: usize) -> Vec<ViewTokenWire> {
        let mut out = Vec::new();
        let mut started = false;
        for t in tokens {
            if started {
                out.push(t.clone());
                continue;
            }
            let Some(off) = t.source_offset else { continue };
            if off >= byte {
                started = true;
                out.push(t.clone());
                continue;
            }
            if let ViewTokenWireKind::Text(s) = &t.kind {
                if off + s.len() > byte {
                    started = true;
                    out.push(text(&s[byte - off..], byte));
                }
            }
        }
        out
    }

    fn word_rule(width: usize) -> WrapRule {
        WrapRule::Word {
            content_width: width,
            gutter_width: 0,
            hanging_indent: false,
            tab_size: visual_layout::TAB_WIDTH,
        }
    }

    /// The property the whole architecture rests on: a run resumed at any row
    /// boundary, with that row's carry, reproduces the rest of the original run.
    ///
    /// Resume is defined over the *source* stream, not over wrapped output —
    /// wrapping is not idempotent, and both callers that resume (a renderer
    /// starting at a viewport anchor, a row index repairing after an edit) slice
    /// the source stream.
    #[test]
    fn resume_at_any_boundary_reproduces_the_run() {
        let inputs = [
            "alpha beta gamma delta epsilon zeta eta theta",
            "supercalifragilisticexpialidocious and more words after it",
            "日本語のテキストです and some latin too",
            "a b c d e f g h i j k l m n o p q r s t u v",
            "        indented text that wraps across several rows here",
        ];
        for input in inputs {
            for width in [6usize, 11, 17, 24] {
                let rule = word_rule(width);
                let source = tokenize(input);
                let full = WrapMachine::run(source.clone(), rule);
                for (i, row) in full.rows.iter().enumerate() {
                    let Some(byte) = row.source_byte else {
                        continue;
                    };
                    let resumed =
                        WrapMachine::run_from(tokens_from(&source, byte), rule, row.carry);
                    let got: Vec<Option<usize>> =
                        resumed.rows.iter().map(|r| r.source_byte).collect();
                    let want: Vec<Option<usize>> =
                        full.rows[i..].iter().map(|r| r.source_byte).collect();
                    assert_eq!(
                        got, want,
                        "resume at row {i} (byte {byte}) diverged for {input:?} at width {width}"
                    );
                }
            }
        }
    }

    /// Rows never exceed the rule's width. The pre-existing char-split let a
    /// chunk's first cluster through regardless of the space left, so a
    /// double-width glyph with one column remaining overflowed and was clipped.
    #[test]
    fn double_width_glyphs_do_not_overflow_the_row() {
        for width in [4usize, 7, 13, 20] {
            let out = WrapMachine::run(tokenize(&"日本語テキスト".repeat(3)), word_rule(width));
            let mut col = 0usize;
            for token in &out.tokens {
                match &token.kind {
                    ViewTokenWireKind::Break => col = 0,
                    ViewTokenWireKind::Text(s) => {
                        col += visual_layout::visual_width(s, col);
                        assert!(
                            col <= width.max(2),
                            "row reached {col} columns at width {width}"
                        );
                    }
                    ViewTokenWireKind::Space => col += 1,
                    _ => {}
                }
            }
        }
    }

    /// A `<XX>` escape on a pane narrower than its 4 columns must not break at
    /// column 0 and strand an empty leading row.
    #[test]
    fn control_byte_on_a_narrow_pane_does_not_emit_an_empty_row() {
        let tokens = vec![ViewTokenWire {
            source_offset: Some(0),
            kind: ViewTokenWireKind::BinaryByte(0x07),
            style: None,
        }];
        let out = WrapMachine::run(tokens, word_rule(2));
        assert_eq!(out.rows.len(), 1, "expected one row, got {:?}", out.rows);
        assert!(!matches!(out.tokens[0].kind, ViewTokenWireKind::Break));
    }

    /// Issue #1363: a continuation row starts with content, not a stranded space.
    #[test]
    fn space_overflow_backs_up_over_the_word() {
        let out = WrapMachine::run(tokenize("aaaa bbbb cccc"), word_rule(12));
        let after_break = out
            .tokens
            .iter()
            .skip_while(|t| !matches!(t.kind, ViewTokenWireKind::Break))
            .nth(1);
        assert!(
            !matches!(after_break.map(|t| &t.kind), Some(ViewTokenWireKind::Space)),
            "continuation row starts with a stranded space: {:?}",
            out.tokens
        );
    }

    /// A word wider than the pane is split rather than looping forever, and no
    /// character is lost.
    #[test]
    fn unbreakable_word_is_split_without_loss() {
        let out = WrapMachine::run(tokenize(&"x".repeat(50)), word_rule(10));
        let joined: String = out
            .tokens
            .iter()
            .filter_map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => Some(s.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(joined, "x".repeat(50));
        assert!(out.rows.len() >= 5);
    }

    /// The grid rule breaks at exact columns, mid-word.
    #[test]
    fn grid_breaks_at_exact_columns() {
        let out = WrapMachine::run(tokenize("abcdefghij"), WrapRule::Grid { cols: 4 });
        let chunks: Vec<&str> = out
            .tokens
            .iter()
            .filter_map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => Some(s.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(chunks, vec!["abcd", "efgh", "ij"]);
    }

    /// Wrap-off rows are the `MAX_SAFE_LINE_WIDTH` chop, expressed as a rule.
    #[test]
    fn chop_breaks_every_n_characters() {
        let out = WrapMachine::run(tokenize(&"y".repeat(25)), WrapRule::Chop { chars: 10 });
        let lens: Vec<usize> = out
            .tokens
            .iter()
            .filter_map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => Some(s.chars().count()),
                _ => None,
            })
            .collect();
        assert_eq!(lens, vec![10, 10, 5]);
    }

    /// A pane too narrow to wrap in emits no breaks at all.
    #[test]
    fn degenerate_width_emits_no_breaks() {
        let rule = word_rule(1);
        assert!(rule.is_degenerate());
        let out = WrapMachine::run(tokenize("hello world"), rule);
        assert!(!out
            .tokens
            .iter()
            .any(|t| matches!(t.kind, ViewTokenWireKind::Break)));
    }

    /// Every row records the first source byte drawn on it — what a row index
    /// stores as a row start — and those advance monotonically.
    #[test]
    fn row_source_bytes_are_monotonic() {
        let out = WrapMachine::run(
            tokenize("alpha beta gamma delta epsilon zeta eta theta iota"),
            word_rule(12),
        );
        let seen: Vec<usize> = out.rows.iter().filter_map(|r| r.source_byte).collect();
        let mut sorted = seen.clone();
        sorted.sort_unstable();
        assert_eq!(seen, sorted);
    }

    /// A token's display width is measured once, not twice.
    ///
    /// The break decision and the split decision both need the width, and the
    /// second measurement existed because `emit_break` moves the column, which
    /// changes where a tab lands. It only has to be redone when the break
    /// actually fires — measuring every token twice doubled the cost of the
    /// wrap machine's second-hottest step on rows that never break at all.
    #[test]
    fn a_token_that_fits_is_measured_once() {
        let token = "hello";

        crate::counters::work::reset();
        let out = WrapMachine::run(
            vec![text(token, 0)],
            WrapRule::Word {
                content_width: 40,
                gutter_width: 0,
                hanging_indent: false,
                tab_size: visual_layout::TAB_WIDTH,
            },
        );
        let measured = crate::counters::work::text_bytes_measured();

        assert_eq!(out.rows.len(), 1);
        assert_eq!(
            measured,
            token.len() as u64,
            "a token that fits its row was measured {measured} bytes' worth, \
             for a {} byte token",
            token.len()
        );
    }

    /// When the break does fire, the width is re-measured against the new
    /// column — a tab is as wide as the distance to the next tab stop, so
    /// carrying the pre-break measurement across would mis-wrap the row.
    #[test]
    fn a_tab_is_remeasured_after_a_break() {
        // `content_width` 10, a row already holding 8 columns, then a token
        // whose width depends on the column it starts at.
        let out = WrapMachine::run(
            vec![text("12345678", 0), text("\tx", 8)],
            WrapRule::Word {
                content_width: 10,
                gutter_width: 0,
                hanging_indent: false,
                tab_size: visual_layout::TAB_WIDTH,
            },
        );

        // The tab token moved to a fresh row, where it is measured from
        // column 0 rather than column 8.
        assert_eq!(out.rows.len(), 2, "the tab token should start a new row");
    }

    /// A tab-indented line's hanging indent is measured with the rule's tab
    /// size — the buffer's — not a fixed 8 (issue #3841). With `tab_size` 4
    /// two leading tabs render as 8 columns, so continuation rows must be
    /// indented by 8, not 16.
    #[test]
    fn hanging_indent_measures_tabs_with_the_rules_tab_size() {
        let line = format!("\t\treturn {}", "word ".repeat(20));
        for (tab_size, expected) in [(4usize, 8usize), (2, 4), (8, 16)] {
            let out = WrapMachine::run(
                tokenize(&line),
                WrapRule::Word {
                    content_width: 40,
                    gutter_width: 0,
                    hanging_indent: true,
                    tab_size,
                },
            );
            assert!(out.rows.len() > 1, "the line should wrap");
            let second = &out.rows[1];
            assert_eq!(
                second.carry.line_indent, expected,
                "hanging indent at tab_size {tab_size}"
            );
            match &out.tokens[second.token_start].kind {
                ViewTokenWireKind::Text(s) => assert_eq!(s, &" ".repeat(expected)),
                other => panic!("continuation row should open with its indent, got {other:?}"),
            }
        }
    }

    /// Tokenize `s` the way `build_base_tokens` does for leading whitespace:
    /// one token per space and per tab, then the rest as words.
    fn tokenize_indented(s: &str) -> Vec<ViewTokenWire> {
        let rest = s.trim_start_matches([' ', '\t']);
        let lead = s.len() - rest.len();
        let mut out: Vec<ViewTokenWire> = s[..lead]
            .char_indices()
            .map(|(i, c)| if c == ' ' { space(i) } else { text("\t", i) })
            .collect();
        out.extend(tokenize(rest).into_iter().map(|mut t| {
            t.source_offset = t.source_offset.map(|o| o + lead);
            t
        }));
        out
    }

    /// Leading whitespace that leaves less than the minimum content width on
    /// a continuation row gets no hanging indent at all. The measurement used
    /// to drop the indent to zero when it grew too wide and then keep
    /// counting the rest of the whitespace from zero, so 20 tabs at tab_size
    /// 8 in a 94-column pane hung continuation rows at 72, and 30 spaces in a
    /// 32-column pane at 7.
    #[test]
    fn overwide_indent_gives_no_hanging_indent() {
        let cases = [
            (format!("{}{}", "\t".repeat(20), "word ".repeat(60)), 8, 94),
            (format!("{}{}", " ".repeat(30), "word ".repeat(30)), 4, 32),
            // Exactly at the limit: the indent plus the minimum content width
            // overflows by one column.
            (format!("{}{}", " ".repeat(23), "word ".repeat(30)), 4, 32),
        ];
        for (line, tab_size, width) in cases {
            let out = WrapMachine::run(
                tokenize_indented(&line),
                WrapRule::Word {
                    content_width: width,
                    gutter_width: 0,
                    hanging_indent: true,
                    tab_size,
                },
            );
            assert!(out.rows.len() > 2, "the line should wrap");
            for (i, row) in out.rows.iter().enumerate().skip(1) {
                assert_eq!(
                    row.carry.line_indent, 0,
                    "row {i} of {line:?} at width {width} should have no hanging indent"
                );
            }
        }
        // One column narrower than the limit keeps its indent.
        let line = format!("{}{}", " ".repeat(22), "word ".repeat(30));
        let out = WrapMachine::run(
            tokenize_indented(&line),
            WrapRule::Word {
                content_width: 32,
                gutter_width: 0,
                hanging_indent: true,
                tab_size: 4,
            },
        );
        assert_eq!(out.rows[1].carry.line_indent, 22);
    }

    /// Mid-line tabs are measured with the rule's tab size too, so a row the
    /// renderer draws at `tab_size` 4 is not broken early as if each tab took
    /// 8 columns.
    #[test]
    fn mid_line_tabs_use_the_rules_tab_size() {
        // `x` and 9 tabs: 36 columns at tab_size 4, 72 at tab_size 8.
        let line = format!("x{}", "\t".repeat(9));
        let rule = |tab_size| WrapRule::Word {
            content_width: 41,
            gutter_width: 0,
            hanging_indent: false,
            tab_size,
        };
        assert_eq!(WrapMachine::run(tokenize(&line), rule(4)).rows.len(), 1);
        assert!(WrapMachine::run(tokenize(&line), rule(8)).rows.len() > 1);
    }
}

/// Columns an atomic escape token takes: `<XX>` for a byte, the marker's
/// own text for a marker.
fn token_cells(kind: &ViewTokenWireKind) -> usize {
    match kind {
        ViewTokenWireKind::BinaryByte(_) => 4,
        ViewTokenWireKind::Marker(m) => m.chars().count(),
        _ => 0,
    }
}
