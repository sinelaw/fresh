//! Per-line render loop.
//!
//! This is the hot path for drawing the editor viewport. It consumes the
//! shared `SelectionContext` / `DecorationContext` carriers along with a
//! concern-scoped `LineRenderInput`, and produces a vector of styled
//! `Line<'static>` plus cursor and per-cell metadata.
//!
//! `render_view_lines` is the orchestrator: per view line it runs the
//! gutter pass, the per-cell pass (`cells`), the cursor-placement passes,
//! inline diagnostics, the tail fills, and the mouse-mapping bookkeeping.
//! The post-loop work (implicit trailing line, EOF tildes) lives in
//! `trailing`. Everything here is quarantined to `orchestration/`.

use super::super::gutter::{render_left_margin, LeftMarginContext};
use super::super::layout::ViewAnchor;
use super::super::spans::push_span_with_map;
use super::contexts::{DecorationContext, SelectionContext};
use super::overlay_sweep::OverlayActiveSet;
use super::selection_sweep::SelectionActiveSet;
use super::tail_fill::{overlay_bg_style, resolve_tail_fill, TailFillInput};
use crate::model::cursor::GoalColumn;
use crate::view::theme::ThemeStyle;
use cells::{render_line_cells, CellPassInput};
use trailing::{
    fill_eof_rows, render_implicit_trailing_line, EofGutter, PostRowAccumulator, PostRowContext,
};

pub(crate) mod bidi_row;
mod cells;
mod trailing;

use crate::app::types::ViewLineMapping;
use crate::config::IndentationGuideMode;
use crate::state::EditorState;
use crate::view::theme::Theme;
use crate::view::ui::view_pipeline::{should_show_line_number, LineStart, ViewLine};
use ratatui::layout::Rect;
use ratatui::style::{Color, Modifier, Style};
use ratatui::text::{Line, Span};
use std::collections::HashSet;

pub(crate) struct LineRenderOutput {
    pub lines: Vec<Line<'static>>,
    pub cursor: Option<(u16, u16)>,
    pub last_line_end: Option<LastLineEnd>,
    pub content_lines_rendered: usize,
    pub view_line_mappings: Vec<ViewLineMapping>,
    /// Whether the rows painted the primary cursor as a block themselves.
    /// When the editor draws the primary (`primary_cursor_by_terminal` is
    /// false) and this is false, the caret sits where no row drew a cell for
    /// it, and the paint marks that cell instead.
    pub primary_cursor_painted: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct LastLineEnd {
    pub pos: (u16, u16),
    pub terminated_with_newline: bool,
}

pub(crate) struct LineRenderInput<'a> {
    pub state: &'a EditorState,
    /// The left margin this pane draws, resolved for *this* pane's line-number
    /// setting (`MarginManager::resolved_left_config`) — not read off
    /// `state.margins`, which is per buffer and may hold another split's.
    pub margin: &'a crate::view::margin::MarginConfig,
    pub theme: &'a Theme,
    /// Display lines from the view pipeline (each line has its own mappings, styles, etc.)
    pub view_lines: &'a [ViewLine],
    pub view_anchor: ViewAnchor,
    pub render_area: Rect,
    pub gutter_width: usize,
    pub selection: &'a SelectionContext,
    pub decorations: &'a DecorationContext,
    pub visible_line_count: usize,
    pub lsp_waiting: bool,
    pub is_active: bool,
    pub line_wrap: bool,
    pub estimated_lines: usize,
    /// Left column offset for horizontal scrolling
    pub left_column: usize,
    /// Whether to show relative line numbers (distance from cursor)
    pub relative_line_numbers: bool,
    /// The terminal's hardware cursor draws the primary cursor: true only
    /// when the frontend has one and this is the pane's only cursor. Every
    /// other cursor — and the primary otherwise — is painted by the editor
    /// (see `char_style::CursorPaint`).
    pub primary_cursor_by_terminal: bool,
    /// Whether to show line numbers in the gutter
    pub show_line_numbers: bool,
    /// Whether the gutter shows byte offsets instead of line numbers
    pub byte_offset_mode: bool,
    /// Whether to show tilde (~) markers on lines past end-of-file
    pub show_tilde: bool,
    /// Background the content rows of this split are painted on:
    /// `theme.editor_bg`, or `Color::Reset` when `editor.use_terminal_bg`
    /// hands the background to the terminal. Rows past end-of-file follow it
    /// unless the theme names `after_eof_bg`.
    pub effective_editor_bg: Color,
    /// Whether to highlight the line containing the cursor
    pub highlight_current_line: bool,
    /// Indentation guide rendering mode.
    pub indentation_guide: IndentationGuideMode,
    /// Glyph used when an indentation guide is drawn.
    pub indentation_guide_glyph: &'a str,
    /// Color indentation guides by indent level (palette slot picked from the
    /// guide's column, one slot per tab stop).
    pub rainbow_indentation: bool,
    /// Per-cell theme key map for the theme inspector (screen_width used for indexing)
    pub cell_theme_map: &'a mut Vec<crate::app::types::CellThemeInfo>,
    /// Screen width for cell_theme_map indexing
    pub screen_width: u16,
}

/// Software-cursor screen position, tracked across all per-line passes.
#[derive(Default)]
struct CursorTracker {
    x: u16,
    y: u16,
    found: bool,
    /// Whether the pass painted the primary cursor as a block itself —
    /// on its character, its line break, or past the end of its line.
    painted: bool,
}

impl CursorTracker {
    /// Record the cursor position unless one was already found.
    fn place(&mut self, x: u16, y: u16) {
        if !self.found {
            self.force(x, y);
        }
    }

    /// Record the cursor position, overriding any earlier hit. Used by
    /// the line-end passes that re-derive a more accurate position.
    fn force(&mut self, x: u16, y: u16) {
        self.x = x;
        self.y = y;
        self.found = true;
    }
}

/// Monotonic cursors for the O(1)-amortised highlight/semantic span
/// lookups (spans are sorted by byte range; the per-cell pass only ever
/// advances these).
#[derive(Default)]
struct SpanCursors {
    highlight: usize,
    semantic: usize,
}

#[derive(Clone, Copy, Debug)]
struct ActiveIndentationGuide {
    column: usize,
    first_line_idx: usize,
    last_line_idx: usize,
}

impl ActiveIndentationGuide {
    /// Resolve the single guide drawn in `active` mode: the indentation guide
    /// of the block enclosing the primary cursor. Block detection reuses the
    /// editor's indent-based folding (`find_fold_range_at_byte`) rather than any
    /// bespoke delimiter heuristics, so a guide spans exactly the rows the
    /// matching fold would hide and the column sits at the block header's
    /// indentation.
    fn for_view_lines(
        mode: IndentationGuideMode,
        is_active_split: bool,
        state: &EditorState,
        view_lines: &[ViewLine],
        primary_cursor_position: usize,
    ) -> Option<Self> {
        use crate::view::folding::indent_folding;

        if mode != IndentationGuideMode::Active || !is_active_split {
            return None;
        }

        let tab_size = normalized_tab_size(state.buffer_settings.tab_size);
        let est_ll = state.buffer.estimated_line_length();
        let max_scan_bytes = crate::config::INDENT_FOLD_MAX_SCAN_LINES * est_ll;
        let max_upward = crate::config::INDENT_FOLD_MAX_UPWARD_SCAN;

        // Target the cursor's line *start*: `find_fold_range_at_byte` matches a
        // fold whose last hidden line starts at or after the target, so probing
        // with the raw cursor byte would miss the enclosing block whenever the
        // cursor sits past the indentation of that block's last line.
        // No line start within reach means the cursor sits inside a line with
        // no foldable indentation structure — nothing to draw a guide for.
        let target_byte =
            indent_folding::find_line_start_byte(&state.buffer, primary_cursor_position)?;
        let (header_byte, body_start_byte, body_end_byte) =
            indent_folding::find_fold_range_at_byte(
                &state.buffer,
                target_byte,
                tab_size,
                max_scan_bytes,
                max_upward,
            )?;

        // The guide sits at the header line's indentation column; every body
        // line is more indented than the header, so each has a cell there.
        let header_line = state
            .buffer
            .get_line(state.buffer.get_line_number(header_byte))?;
        let column = indent_folding::slice_indent(&header_line, tab_size).0;

        // Map the fold's hidden byte range onto the visible view-line indices.
        let first_line_idx = view_lines
            .iter()
            .position(|line| line.source_start_byte.is_some_and(|b| b >= body_start_byte))?;
        let last_line_idx = view_lines
            .iter()
            .enumerate()
            .rev()
            .find(|(_, line)| line.source_start_byte.is_some_and(|b| b < body_end_byte))
            .map(|(idx, _)| idx)?;
        if first_line_idx > last_line_idx {
            return None;
        }

        Some(Self {
            column,
            first_line_idx,
            last_line_idx,
        })
    }

    fn column_for_line(self, line_idx: usize) -> Option<usize> {
        (line_idx >= self.first_line_idx && line_idx <= self.last_line_idx).then_some(self.column)
    }
}

fn normalized_tab_size(tab_size: usize) -> usize {
    match tab_size {
        0 => 4,
        n => n,
    }
}

/// Leading-indent classification of a single view line for guide drawing.
/// Returns `(indent_width, has_content)`. `None` means the row contributes no
/// guide and does not affect the indentation staircase — soft-wrap
/// continuations and plugin-injected rows.
fn view_line_indent(line: &ViewLine, tab_size: usize) -> Option<(usize, bool)> {
    if line.source_start_byte.is_none()
        || matches!(
            line.line_start,
            LineStart::AfterBreak | LineStart::AfterInjectedNewline
        )
    {
        return None;
    }

    // `line.text` is display text with tabs already expanded to spaces, so the
    // measured width matches the rendered column of each leading cell.
    let (width, all_blank) =
        crate::view::folding::indent_folding::slice_indent(line.text.as_bytes(), tab_size);
    Some((width, !all_blank))
}

/// Computes `all`-mode indentation-guide columns one visible row at a time
/// while walking the viewport top-to-bottom. It keeps an indentation staircase
/// (`stack`) of the open ancestor indent widths; per-row columns are written
/// into a caller-owned buffer, so a full render adds no per-frame heap
/// allocation beyond these reused buffers.
#[derive(Default)]
struct GuideColumnScanner {
    stack: Vec<usize>,
}

impl GuideColumnScanner {
    /// Write the guide columns for `line` into `out` and advance the staircase.
    ///
    /// `next_content_indent` is the indentation of the next non-blank source row
    /// below `line` (looked up by the caller), used only when `line` is blank.
    fn columns_for(
        &mut self,
        line: &ViewLine,
        tab_size: usize,
        next_content_indent: Option<usize>,
        out: &mut Vec<usize>,
    ) {
        match view_line_indent(line, tab_size) {
            // Content row: its guides are the open ancestors strictly to its
            // left; it then becomes an ancestor for the rows below.
            Some((width, true)) => {
                while self.stack.last().is_some_and(|&w| w >= width) {
                    self.stack.pop();
                }
                fill_guide_columns(&self.stack, width, tab_size, out);
                self.stack.push(width);
            }
            // Blank (empty or whitespace-only) row: draw the enclosing block's
            // guides straight through it so they stay continuous, without
            // disturbing the staircase. The guides shown are those of the
            // *deeper* of the row above (the open block) and the row below (the
            // upcoming content) — so guides flow into a nested body even when the
            // blank line sits directly under the block opener, before any body
            // row has been seen (e.g. the empty line right after `fn f() {`).
            Some((_, false)) => {
                let above = self.stack.last().copied().unwrap_or(0);
                let level = above.max(next_content_indent.unwrap_or(0));
                let cut = self.stack.partition_point(|&w| w < level);
                fill_guide_columns(&self.stack[..cut], level, tab_size, out);
            }
            // Soft-wrap continuation row: it carries no indent of its own, but
            // its wrap-indent padding aligns under the parent line's leading
            // whitespace. Replay the parent content row's guides through that
            // padding so the staircase runs unbroken across the wrap. The padding
            // width is the row's leading run of byte-less cells (empty when
            // `wrap_indent` is off, which correctly yields no guides). Computed
            // against the open ancestors without mutating the staircase — a
            // continuation opens no block.
            None if matches!(line.line_start, LineStart::AfterBreak) => {
                let pad_width = line
                    .char_source_bytes
                    .iter()
                    .take_while(|b| b.is_none())
                    .count();
                let cut = self.stack.partition_point(|&w| w < pad_width);
                fill_guide_columns(&self.stack[..cut], pad_width, tab_size, out);
            }
            // Injected / source-less row: no guides, staircase untouched.
            None => out.clear(),
        }
    }
}

/// Indentation of the next non-blank source row at or after `start_idx`, used to
/// flow blank-line guides into an upcoming nested body. Blank and
/// continuation/injected rows are skipped; `None` if none remain.
fn next_content_indent(
    view_lines: &[ViewLine],
    start_idx: usize,
    tab_size: usize,
) -> Option<usize> {
    view_lines
        .get(start_idx..)
        .into_iter()
        .flatten()
        .find_map(|line| match view_line_indent(line, tab_size) {
            Some((width, true)) => Some(width),
            _ => None,
        })
}

/// Reconstruct the open-ancestor indentation stack as of the buffer line
/// starting at `first_visible_line_start`, by walking the buffer *upward*.
///
/// This is exactly the staircase a [`GuideColumnScanner`] would hold had it
/// scanned every line from the buffer's start: the strictly-increasing indent
/// widths of the enclosing blocks. Deriving the seed from the buffer's absolute
/// indentation — rather than from the handful of `view_lines` that precede the
/// viewport (there are none under vertical scroll, since `view_lines` begins at
/// the viewport top) — makes a row's guide columns depend only on absolute
/// indentation. A block whose opening line has scrolled above the viewport then
/// still contributes its guide to the interior rows below it, instead of the
/// guide vanishing until the opener scrolls back into view.
fn prime_guide_stack_from_buffer(
    buffer: &crate::model::buffer::Buffer,
    first_visible_line_start: usize,
    tab_size: usize,
    max_upward_lines: usize,
) -> Vec<usize> {
    use crate::view::folding::indent_folding::{find_line_start_byte, slice_indent};

    // Collected in decreasing order while walking up, then reversed.
    let mut ancestors_desc: Vec<usize> = Vec::new();
    let mut min_indent_seen = usize::MAX;
    let mut line_start = first_visible_line_start;

    // Bound the upward scan to a fixed window (mirroring the active-mode fold
    // search) so this never degrades into a full-buffer scan for a viewport
    // sitting deep inside one enormous top-level block.
    for _ in 0..max_upward_lines {
        if line_start == 0 {
            break;
        }
        let Some(prev_line_start) = find_line_start_byte(buffer, line_start - 1) else {
            break;
        };
        // Slice the previous line's content *excluding* its trailing `\n` (at
        // `line_start - 1`) so a whitespace-only line is correctly classified
        // as blank rather than as content ending in a newline.
        let content = buffer.slice_bytes(prev_line_start..line_start - 1);
        let (width, all_blank) = slice_indent(&content, tab_size);
        // Each strictly-shallower content line opens an enclosing block; once we
        // reach column 0 the staircase is complete.
        if !all_blank && width < min_indent_seen {
            ancestors_desc.push(width);
            min_indent_seen = width;
            if width == 0 {
                break;
            }
        }
        line_start = prev_line_start;
    }

    ancestors_desc.reverse();
    ancestors_desc
}

/// Fill `out` with the guide columns for a line of indent `width` whose open
/// ancestors (strictly increasing, all `< width`) are `ancestors`. Any indent
/// level shallower than the shallowest known ancestor has scrolled off-screen,
/// so its guides fall back to tab stops — the same fallback used when no
/// ancestor is visible at all — keeping a scrolled view's staircase continuous.
fn fill_guide_columns(ancestors: &[usize], width: usize, tab_size: usize, out: &mut Vec<usize>) {
    out.clear();
    // Everything below the shallowest visible ancestor (or the whole indent, if
    // none is visible) is drawn at tab stops: those enclosing openers have
    // scrolled above the viewport, so their exact columns are unknown and we
    // assume regular tab-width indents. Filling this gap with the same tab-stop
    // rule the empty-stack case uses stops deeper rows from dropping the
    // intermediate guides that shallower rows still draw (which showed up as a
    // staircase gap when a block's opener sat beyond the upward scan window).
    let boundary = ancestors.first().copied().unwrap_or(width);
    let step = normalized_tab_size(tab_size);
    let mut col = 0;
    while col < boundary {
        out.push(col);
        col += step;
    }
    out.extend_from_slice(ancestors);
}

/// Append guide glyphs for `guide_columns` lying *beyond* the row's own rendered
/// content (`content_visual_end` is the first visual column past it). The
/// per-cell pass already draws guides on existing leading-whitespace cells; this
/// fills in guide columns that have no cell to restyle — the case for empty rows
/// (no cells at all) and whitespace-only rows narrower than their guides — so the
/// vertical guides run continuously through blank lines. Synthesised cells map to
/// no source byte, exactly like the tail fill. Code rows pass through untouched:
/// their guide columns all sit inside their indent, so none exceed
/// `content_visual_end`.
#[allow(clippy::too_many_arguments)]
fn append_blank_line_guides(
    guide_columns: &[usize],
    content_visual_end: usize,
    left_col: usize,
    content_width: usize,
    glyph: char,
    style: Style,
    rainbow_theme: Option<&Theme>,
    tab_size: usize,
    rendered_cols: &mut usize,
    line_spans: &mut Vec<Span<'static>>,
    line_view_map: &mut Vec<Option<usize>>,
) {
    // Deepest guide column needing synthesis: past the rendered content and not
    // scrolled off the left edge.
    let Some(last_col) = guide_columns
        .iter()
        .copied()
        .filter(|&c| c >= content_visual_end && c >= left_col)
        .max()
    else {
        return;
    };
    let start = content_visual_end.max(left_col);
    // Clamp to the visible content area so guides never spill past the viewport.
    let end_col = last_col.min(left_col + content_width.saturating_sub(1));
    if end_col < start {
        return;
    }

    if let Some(theme) = rainbow_theme {
        let tab_size = normalized_tab_size(tab_size);
        for col in start..=end_col {
            let (ch, cell_style) = if guide_columns.contains(&col) {
                (
                    glyph,
                    style.theme_fg(theme, Theme::indent_rainbow_key(col / tab_size)),
                )
            } else {
                (' ', style)
            };
            push_span_with_map(line_spans, line_view_map, ch.to_string(), cell_style, None);
        }
    } else {
        let mut text = String::with_capacity(end_col + 1 - start);
        for col in start..=end_col {
            text.push(if guide_columns.contains(&col) {
                glyph
            } else {
                ' '
            });
        }
        push_span_with_map(line_spans, line_view_map, text, style, None);
    }
    *rendered_cols += end_col + 1 - start;
}

pub(crate) fn render_view_lines(input: LineRenderInput<'_>) -> LineRenderOutput {
    use crate::view::folding::indent_folding;

    let LineRenderInput {
        state,
        margin,
        theme,
        view_lines,
        view_anchor,
        render_area,
        gutter_width,
        selection,
        decorations,
        visible_line_count,
        lsp_waiting,
        is_active,
        line_wrap,
        estimated_lines,
        left_column,
        relative_line_numbers,
        primary_cursor_by_terminal,
        show_line_numbers,
        byte_offset_mode,
        show_tilde,
        effective_editor_bg,
        highlight_current_line,
        indentation_guide,
        indentation_guide_glyph,
        rainbow_indentation,
        cell_theme_map,
        screen_width,
    } = input;

    prefill_cell_theme_map(cell_theme_map, screen_width, render_area, gutter_width);

    let primary_cursor_position = selection.primary_cursor_position;
    // The column the primary cursor is aiming for, which is what decides
    // between two rows that each have a claim on one byte (see `RowEnd`).
    let primary_goal_column = selection.primary_goal_column;
    // The line relative line numbers count from: this split's own primary
    // cursor, derived here rather than read from a per-buffer cache that
    // another split or window could have left behind.
    let cursor_line_number = state.line_of_position(primary_cursor_position);

    // Compute cursor line start byte — universal key for cursor line highlight
    // Or-floor rather than the exact start: on a line longer than the scan
    // window the highlight covers the window instead of the whole line, which
    // is what is on screen anyway.
    let cursor_line_start_byte =
        indent_folding::line_start_byte_or_floor(&state.buffer, primary_cursor_position);

    // Exclusive end of the cursor's logical line. A view sub-row whose first
    // source byte falls in `[cursor_line_start_byte, cursor_line_end_byte)`
    // belongs to the same logical line as the cursor — even if a plugin
    // soft-break (compose-mode wrapping) put the sub-row's start mid-line.
    // Without this, the highlight only landed on the *first* visual sub-row
    // of a soft-wrapped paragraph (issue #1790). Computed by direct byte scan.
    let cursor_line_end_byte =
        indent_folding::line_end_byte_or_ceiling(&state.buffer, primary_cursor_position);

    let active_indentation_guide = ActiveIndentationGuide::for_view_lines(
        indentation_guide,
        is_active,
        state,
        view_lines,
        primary_cursor_position,
    );
    // Resolve the guide glyph once (single display cell; falls back to `▏`),
    // matching the per-cell pass — used for blank-line guide synthesis.
    let guide_glyph_char = {
        let c = indentation_guide_glyph.trim().chars().next().unwrap_or('▏');
        if crate::primitives::display_width::char_width(c) != 1 {
            '▏'
        } else {
            c
        }
    };
    // `all`-mode guide columns are scanned lazily, one row at a time, as the
    // render loop walks the viewport. The scanner is only built for `all` mode
    // (the default `none` and `active` modes skip it entirely). Its staircase is
    // seeded from the buffer's *absolute* indentation above the first visible
    // row (not from the preceding `view_lines`, which under vertical scroll
    // start at the viewport top and so carry no ancestor context). This keeps a
    // row's guides identical regardless of scroll offset — a block whose opener
    // has scrolled off the top still draws its guide on the interior rows.
    let mut guide_column_scanner = (indentation_guide == IndentationGuideMode::All).then(|| {
        let first_visible_source = view_lines
            .get(view_anchor.start_line_idx..)
            .into_iter()
            .flatten()
            .find_map(|line| line.source_start_byte);
        let stack = match first_visible_source {
            Some(src) => match indent_folding::find_line_start_byte(&state.buffer, src) {
                Some(line_start) => prime_guide_stack_from_buffer(
                    &state.buffer,
                    line_start,
                    state.buffer_settings.tab_size,
                    crate::config::INDENT_FOLD_MAX_UPWARD_SCAN,
                ),
                None => Vec::new(),
            },
            None => Vec::new(),
        };
        GuideColumnScanner { stack }
    });

    // Cursors for O(1) amortized span lookups (spans are sorted by byte range)
    let mut span_cursors = SpanCursors::default();
    // Linear-range + block-rect selection sweep. The cell loop just
    // asks `contains(byte_pos, byte_index)` — see SelectionActiveSet.
    let mut selection_sweep = SelectionActiveSet::new(&selection.ranges, &selection.block_rects);

    // Overlay sweep: O(1) amortised per cell, zero allocation per cell.
    // Line-sweep over the viewport overlays. See `OverlayActiveSet`
    // for the contract — this is the per-render-call state machine
    // that knows which overlays cover the byte the cell loop is
    // currently on, and which ones touched the current visual row
    // (fuel for the `extend_to_line_end` tail-fill).
    let mut overlay_sweep = OverlayActiveSet::new(
        &decorations.viewport_overlays,
        &decorations.overlay_position_index,
    );

    let mut lines: Vec<Line<'static>> = Vec::new();
    let mut view_line_mappings: Vec<ViewLineMapping> = Vec::new();
    // Reused across rows so `all`-mode guide-column computation allocates at
    // most once per render (when its capacity first grows).
    let mut guide_columns_buf: Vec<usize> = Vec::new();
    let mut lines_rendered = 0usize;
    let mut view_iter_idx = view_anchor.start_line_idx;
    let mut cursor = CursorTracker::default();
    // ANSI parser state threaded across the soft-wrapped continuation rows
    // of a single logical line. Terminal scrollback stores each terminal
    // line as one *unwrapped* logical line, so a long colored line wraps
    // into several view rows here; without carrying the parser, every row
    // after the first reset to the default style (colors vanished, and an
    // SGR sequence split across the wrap showed up as literal text). Reset
    // at each new logical line below.
    let mut ansi_parser: Option<crate::primitives::ansi::AnsiParser> = None;
    let mut last_line_end: Option<LastLineEnd> = None;
    let mut last_gutter_num: Option<usize> = None;
    let mut trailing_empty_line_rendered = false;
    let mut is_on_cursor_line = false;

    let is_empty_buffer = state.buffer.is_empty();

    // Base direction of each view row's paragraph (bidi), under the
    // document's own paragraph direction.
    let para_mode = state.buffer_settings.paragraph_direction;
    let row_para_rtl = bidi_row::paragraph_directions(view_lines, para_mode, |byte| {
        crate::view::line_direction::buffer_line_rtl(&state.buffer, byte, para_mode)
    });
    // A row the pipeline did not produce (the empty buffer's one line) has
    // no letters: it takes the document's default.
    let default_para_rtl = fresh_core::bidi::enabled() && para_mode.default_rtl();

    loop {
        // Get the current ViewLine from the pipeline
        let current_view_line_idx = view_iter_idx;
        let current_view_line = if let Some(vl) = view_lines.get(current_view_line_idx) {
            vl
        } else if is_empty_buffer && lines_rendered == 0 {
            // Handle empty buffer case - create a minimal line
            static EMPTY_LINE: std::sync::OnceLock<ViewLine> = std::sync::OnceLock::new();
            EMPTY_LINE.get_or_init(|| ViewLine {
                text: String::new(),
                source_start_byte: None,
                char_source_bytes: Vec::new(),
                char_styles: Vec::new(),
                char_visual_cols: Vec::new(),
                visual_to_char: Vec::new(),
                tab_starts: HashSet::new(),
                line_start: LineStart::Beginning,
                ends_with_newline: false,
                virtual_gutter_glyph: None,
                virtual_line_style: None,
                virtual_text: None,
            })
        } else {
            break;
        };

        // `line_content` borrows the ViewLine's text directly — no per-line
        // `String::clone`; the borrow is valid for the whole per-line body
        // since `current_view_line` is a shared reference into `view_lines`.
        let line_content: &str = &current_view_line.text;
        let line_has_newline = current_view_line.ends_with_newline;
        let line_char_source_bytes = &current_view_line.char_source_bytes;
        let line_start_type = current_view_line.line_start;

        view_iter_idx += 1;

        if lines_rendered >= visible_line_count {
            break;
        }

        // Use the elegant pipeline's should_show_line_number function
        // This correctly handles: injected content, wrapped continuations, and source lines
        let mut show_line_number = should_show_line_number(current_view_line);

        // A collapsed fold's header row always owns a source line, even when
        // that line is empty: the placeholder `apply_folding` appends then
        // sits *in front of* the row's only source character (its newline),
        // which reads to `should_show_line_number` as an injected row. Left
        // alone it costs the row both its number and — because the fold
        // indicator is keyed off `line_start_byte` — its `▸` arrow, so the
        // hidden line looks like text the editor silently replaced with
        // "..." rather than a fold anyone can see or click open (#3031).
        if !show_line_number && !line_start_type.is_continuation() {
            show_line_number = current_view_line.source_start_byte.is_some_and(|byte| {
                decorations
                    .fold_indicators
                    .get(&byte)
                    .is_some_and(|indicator| indicator.collapsed)
            });
        }

        // is_continuation means "don't show line number" for rendering purposes
        let is_continuation = !show_line_number;

        // Per-line byte offset — universal key for all fold/diagnostic/indicator lookups
        let line_start_byte: Option<usize> = if !is_continuation {
            line_char_source_bytes
                .iter()
                .find_map(|opt| *opt)
                .or_else(|| {
                    // Trailing empty line (after final newline) has no source bytes,
                    // but its logical position is buffer.len() — needed for diagnostic
                    // gutter markers placed at the end of the file.
                    if line_content.is_empty() && line_start_type == LineStart::AfterSourceNewline {
                        Some(state.buffer.len())
                    } else {
                        None
                    }
                })
        } else {
            None
        };

        // Byte the diagnostics on this row are keyed off. Normally the row's
        // own start, but the single row of an empty buffer has none: it holds
        // no characters, and with no preceding newline it arrives here as
        // `Beginning` rather than `AfterSourceNewline`, so the fallback above
        // does not catch it. Its logical position is byte 0. Without this, a
        // diagnostic on a brand-new file — "`main` function not found", say —
        // was counted in the status bar but drew neither its gutter marker nor
        // its inline message, and only a typed line break brought it out
        // (issue #3484).
        //
        // Deliberately separate from `line_start_byte`: that value also decides
        // whether the row takes the cursor-line highlight, and a row with no
        // content cells can only have its gutter painted, so widening it there
        // would half-light the first row of every empty file. That is a change
        // this fix has no reason to make.
        // `is_empty_buffer` is the same flag that decides whether this row
        // exists at all, so the row's existence and its position cannot drift.
        let diagnostic_anchor_byte: Option<usize> =
            line_start_byte.or_else(|| (!is_continuation && is_empty_buffer).then_some(0));

        // Track whether this line is the cursor line (for current line highlighting).
        // Non-continuation lines check their start byte; continuation lines inherit.
        // We use a range check (rather than equality with the logical-line start)
        // so plugin-injected soft-break sub-rows — whose first source byte lands
        // mid-line — are still recognised as belonging to the cursor's logical
        // line (issue #1790).
        if !is_continuation {
            is_on_cursor_line = line_start_byte
                .is_some_and(|b| b >= cursor_line_start_byte && b < cursor_line_end_byte);
        }

        // Gutter display number — line number for small files, byte offset for large files
        let gutter_num = if let Some(byte) = line_start_byte {
            let n = if byte_offset_mode {
                byte
            } else {
                state.buffer.get_line_number(byte)
            };
            last_gutter_num = Some(n);
            n
        } else if !is_continuation {
            // Non-continuation line with no source bytes (trailing empty line
            // produced by ViewLineIterator after final newline).
            // For empty buffers (last_gutter_num is None), show line 0 (displays as "1").
            last_gutter_num.map_or(0, |n| n + 1)
        } else {
            0
        };

        lines_rendered += 1;

        // Screen row this line will occupy (rows already pushed)
        let current_row = lines.len() as u16;

        // Apply horizontal scrolling - skip characters before left_column
        let left_col = left_column;

        let mut line_spans = Vec::new();
        let mut line_view_map: Vec<Option<usize>> = Vec::new();

        // Render left margin (indicators + line numbers + separator)
        render_left_margin(
            &LeftMarginContext {
                state,
                margin,
                theme,
                is_continuation,
                line_start_byte,
                diagnostic_anchor_byte,
                gutter_num,
                estimated_lines,
                diagnostic_lines: &decorations.diagnostic_lines,
                line_indicators: &decorations.line_indicators,
                fold_indicators: &decorations.fold_indicators,
                cursor_line_start_byte,
                cursor_line_number,
                relative_line_numbers,
                show_line_numbers,
                byte_offset_mode,
                highlight_current_line,
                is_active,
                virtual_gutter_glyph: current_view_line.virtual_gutter_glyph.as_ref(),
                terminal_bg: effective_editor_bg == Color::Reset,
            },
            &mut line_spans,
            &mut line_view_map,
        );

        // Performance optimization: For very long lines, only process visible characters.
        // Calculate the maximum characters we might need to render based on screen width.
        // For wrapped lines, we need enough characters to fill the visible viewport;
        // for non-wrapped lines, we only need one screen width worth.
        let visible_lines_remaining = visible_line_count.saturating_sub(lines_rendered);
        let max_visible_chars = if line_wrap {
            // With wrapping: might need chars for multiple wrapped lines.
            // Be generous to avoid cutting off wrapped content.
            (render_area.width as usize)
                .saturating_mul(visible_lines_remaining.max(1))
                .saturating_add(200)
        } else {
            // Without wrapping: only need one line worth of characters
            (render_area.width as usize).saturating_add(100)
        };
        let max_chars_to_process = left_col.saturating_add(max_visible_chars);

        // A soft-wrap continuation (`AfterBreak`) keeps the running ANSI
        // state so colors persist across the wrap; any other line start
        // begins a fresh logical line, so reset to the default style.
        if line_start_type != LineStart::AfterBreak {
            ansi_parser = None;
        }

        // Advance the `all`-mode guide scanner for this row and capture its
        // guide columns into the reused buffer (empty in `none`/`active` mode).
        if let Some(scanner) = guide_column_scanner.as_mut() {
            let tab_size = state.buffer_settings.tab_size;
            // Blank rows look ahead to the next content row so their guides flow
            // into an upcoming nested body; content rows don't need it.
            let next_indent = match view_line_indent(current_view_line, tab_size) {
                Some((_, false)) => {
                    next_content_indent(view_lines, current_view_line_idx + 1, tab_size)
                }
                _ => None,
            };
            scanner.columns_for(
                current_view_line,
                tab_size,
                next_indent,
                &mut guide_columns_buf,
            );
        } else {
            guide_columns_buf.clear();
        }

        // The single active-mode guide column for this row (None in other
        // modes); reused by the cell pass and the blank-line guide synthesis.
        let active_guide_col =
            active_indentation_guide.and_then(|guide| guide.column_for_line(current_view_line_idx));

        // Byte offset of the logical line this row belongs to. Block-selection
        // rectangles state their columns as byte offsets within a line
        // (`cursor.position - line_start`), so the cell pass converts each
        // cell's source byte into that same unit — see
        // `SelectionActiveSet::contains`. Read from the row's own first source
        // byte so a soft-wrapped continuation resolves to its logical line
        // rather than to the row it starts. Only paid when a block rect
        // exists, which is nearly never.
        let block_line_start_byte: Option<usize> = if selection.block_rects.is_empty() {
            None
        } else {
            current_view_line.source_start_byte.and_then(|byte| {
                state
                    .buffer
                    .line_start_offset(state.buffer.get_line_number(byte))
            })
        };

        // Where the row's content starts in the span list and the view map:
        // everything before is the gutter, which bidi leaves in place.
        let content_span_start = line_spans.len();
        let content_map_start = line_view_map.len();

        // Per-cell pass: walk the line's characters and emit styled spans
        let cells = render_line_cells(
            CellPassInput {
                state,
                theme,
                view_line: current_view_line,
                selection,
                decorations,
                gutter_num,
                block_line_start_byte,
                current_row,
                render_area,
                gutter_width,
                screen_width,
                left_col,
                max_chars_to_process,
                lsp_waiting,
                is_active,
                primary_cursor_by_terminal,
                is_on_cursor_line,
                highlight_current_line,
                indentation_guide,
                indentation_guide_glyph,
                rainbow_indentation,
                indentation_guide_columns: &guide_columns_buf,
                active_indentation_guide_col: active_guide_col,
            },
            &mut selection_sweep,
            &mut overlay_sweep,
            &mut span_cursors,
            &mut cursor,
            &mut ansi_parser,
            cell_theme_map.as_mut_slice(),
            &mut line_spans,
            &mut line_view_map,
        );
        let mut rendered_cols = cells.rendered_cols;

        // Bidi: put the row's cells into visual order (and right-align an
        // RTL paragraph). Runs before any caret is located, so the caret,
        // the hit-test mapping and Up/Down all read the visual layout.
        let para_rtl = row_para_rtl
            .get(current_view_line_idx)
            .copied()
            .unwrap_or(default_para_rtl);
        // The byte a caret at this row's logical end sits on: its newline's,
        // or the buffer's end on a last line with none. A row that wraps
        // has none: the byte after its last cell can be the next row's start
        // too, so `locate_cursor_in_view_map` decides which row the caret is
        // on. Only an RTL row uses it.
        let bidi_eol_byte: Option<usize> = if !para_rtl {
            None
        } else {
            let n = line_char_source_bytes.len();
            if line_has_newline && n > 0 {
                line_char_source_bytes.get(n - 1).copied().flatten()
            } else {
                current_view_line
                    .char_source_bytes
                    .iter()
                    .zip(line_content.chars())
                    .filter_map(|(m, ch)| m.map(|b| b + ch.len_utf8()))
                    .last()
                    .filter(|&end| end >= state.buffer.len())
            }
        };
        let bidi_row = if fresh_core::bidi::enabled() {
            let content_cols = render_area.width.saturating_sub(gutter_width as u16) as usize;
            let pad_style = if is_on_cursor_line && highlight_current_line && is_active {
                Style::default().theme_bg(theme, "editor.current_line_bg")
            } else {
                Style::default()
            };
            bidi_row::reorder_row(
                &mut line_spans,
                &mut line_view_map,
                content_span_start,
                content_map_start,
                para_rtl,
                Some(content_cols),
                bidi_eol_byte,
                pad_style,
            )
        } else {
            None
        };
        if let Some(br) = &bidi_row {
            rendered_cols += br.pad;
        }

        // Virtual-space block selections are true rectangles: paint the part
        // of any block rect that extends past this row's content with the
        // selection background, so the on-screen rectangle matches what a
        // block copy/insert will act on. Skips wrapped continuation rows —
        // block columns are line-relative.
        if state.buffer_settings.virtual_space.block_beyond_eol()
            && !selection.block_rects.is_empty()
            && !matches!(
                line_start_type,
                LineStart::AfterBreak | LineStart::AfterInjectedNewline
            )
        {
            let row_len = line_content.trim_end_matches(['\r', '\n']).len();
            let overlap = selection
                .block_rects
                .iter()
                .filter(|(start_line, _, end_line, end_col)| {
                    *start_line <= gutter_num && gutter_num <= *end_line && *end_col > row_len
                })
                .map(|(_, start_col, _, end_col)| ((*start_col).max(row_len), *end_col))
                .fold(None::<(usize, usize)>, |acc, (s, e)| match acc {
                    Some((as_, ae)) => Some((as_.min(s), ae.max(e))),
                    None => Some((s, e)),
                });
            if let Some((sel_start, sel_end)) = overlap {
                let content_cols = render_area.width.saturating_sub(gutter_width as u16) as usize;
                let gap = (sel_start - row_len).min(content_cols.saturating_sub(rendered_cols));
                if gap > 0 {
                    push_span_with_map(
                        &mut line_spans,
                        &mut line_view_map,
                        " ".repeat(gap),
                        Style::default(),
                        None,
                    );
                    rendered_cols += gap;
                }
                // Match the per-cell sweep: block columns are half-open,
                // so the rectangle is `sel_end - sel_start` wide — exactly
                // what `copy_block_selection_text` pads a short line to.
                let sel_len = (sel_end - sel_start).min(content_cols.saturating_sub(rendered_cols));
                if sel_len > 0 {
                    push_span_with_map(
                        &mut line_spans,
                        &mut line_view_map,
                        " ".repeat(sel_len),
                        Style::default().theme_bg(theme, "editor.selection_bg"),
                        None,
                    );
                    rendered_cols += sel_len;
                }
            }
        }

        if !line_has_newline {
            // The end-of-line cursor can only be placed on rows whose final
            // screen y is already known: empty rows, unwrapped rows, or rows
            // with empty content (wrapped non-empty rows may still grow).
            let seg_y = (line_spans.is_empty() || !line_wrap || line_content.is_empty())
                .then_some(current_row);
            place_line_end_cursor(
                &LineEndCursorInput {
                    view_line: current_view_line,
                    selection,
                    buffer_len: state.buffer.len(),
                    theme,
                    is_active,
                    primary_cursor_by_terminal,
                    gutter_width,
                    left_col,
                    col_offset: cells.col_offset,
                    seg_y,
                    rtl_pad_span: bidi_row
                        .as_ref()
                        .filter(|br| para_rtl && br.pad > 0)
                        .map(|_| content_span_start),
                },
                &mut cursor,
                &mut line_spans,
                &mut line_view_map,
            );
        }

        // Where THIS row's text ends. Per row, and `None` until a source cell is
        // found: a row that draws none, empty or carrying only decoration, has
        // no text end of its own and must not inherit another row's.
        let mut row_text_end_x: Option<u16> = None;
        // Once per row, for everything that asks where the row ends: the
        // caret gate below, the trailing fill's byte, and the row's mapping.
        // Each re-deriving it walked `view_line.text` again for the same
        // answer, and a second derivation is where the fill and the mapping
        // came to disagree (issue #4075).
        let row_end = row_end(current_view_line, &state.buffer);
        if !line_spans.is_empty() {
            if let Some(x) = locate_cursor_in_view_map(
                &line_view_map,
                primary_cursor_position,
                cursor_line_start_byte,
                cursor_line_end_byte,
                row_end,
                bidi_row.as_ref().filter(|_| para_rtl).map(|br| br.eol_x),
                primary_goal_column,
                gutter_width,
                is_on_cursor_line,
                current_row,
                &mut cursor,
            ) {
                row_text_end_x = Some(x);
            }
        }

        let content_width = render_area.width.saturating_sub(gutter_width as u16) as usize;
        let cursor_line_active = is_on_cursor_line && highlight_current_line && is_active;

        // Draw indentation guides *through* this row at guide columns the
        // per-cell pass could not reach — i.e. columns past the row's own
        // leading whitespace. Blank and empty rows have few or no leading-space
        // cells to restyle, so without this their guides would gap out; here the
        // missing guide cells (and the plain spaces between them) are synthesised
        // so guides stay vertically continuous across blank lines. Code rows
        // never trigger this (their guide columns all fall inside their indent).
        let row_can_have_guides = current_view_line.source_start_byte.is_some()
            && !matches!(
                line_start_type,
                LineStart::AfterBreak | LineStart::AfterInjectedNewline
            );
        if row_can_have_guides {
            let synth_columns: &[usize] = match indentation_guide {
                IndentationGuideMode::All => &guide_columns_buf,
                IndentationGuideMode::Active => active_guide_col.as_slice(),
                IndentationGuideMode::None => &[],
            };
            let mut guide_style = Style::default().theme_fg(theme, "editor.indentation_guide_fg");
            if cursor_line_active {
                guide_style = guide_style.theme_bg(theme, "editor.current_line_bg");
            } else if cells.first_line_byte_pos.is_some() && cells.last_line_byte_pos.is_some() {
                // Match the tail fill: a full-width overlay band must run
                // under the synthesised guide cells too, or blank rows in
                // the range show a bg hole where the guides sit.
                if let Some(bg) = overlay_sweep
                    .fill_overlay()
                    .and_then(|o| overlay_bg_style(o, theme))
                    .and_then(|s| s.bg)
                {
                    guide_style = guide_style.bg(bg);
                }
            }
            append_blank_line_guides(
                synth_columns,
                left_col + rendered_cols,
                left_col,
                content_width,
                guide_glyph_char,
                guide_style,
                rainbow_indentation.then_some(theme),
                state.buffer_settings.tab_size,
                &mut rendered_cols,
                &mut line_spans,
                &mut line_view_map,
            );
        }

        // Inline diagnostic text: render after line content (before extend_to_line_end fill).
        // Only for non-continuation lines that have a diagnostic overlay.
        if let Some(lsb) = diagnostic_anchor_byte {
            if let Some((message, diag_style)) = decorations.diagnostic_inline_texts.get(&lsb) {
                append_inline_diagnostic(
                    message,
                    diag_style,
                    content_width,
                    cursor_line_active,
                    Style::default().theme_bg(theme, "editor.current_line_bg"),
                    &mut rendered_cols,
                    &mut line_spans,
                    &mut line_view_map,
                );
            }
        }

        // For virtual rows (no source bytes), inherit from previous row
        let prev_line_end_byte = view_line_mappings
            .last()
            .map(|prev: &ViewLineMapping| prev.line_end_byte)
            .unwrap_or(0);
        let line_end_byte =
            row_line_end_byte(current_view_line, prev_line_end_byte, state.buffer.len());

        // Paint trailing columns with the overlay-extend bg, or fall
        // back to the virtual-line bg. See `tail_fill` for the policy.
        let remaining_cols = content_width.saturating_sub(rendered_cols);
        if remaining_cols > 0 {
            if let Some(fill) = resolve_tail_fill(TailFillInput {
                current_view_line,
                theme,
                overlay_fill: overlay_sweep.fill_overlay(),
                syntax_extend_bg: cells.syntax_extend_bg,
                first_line_byte_pos: cells.first_line_byte_pos,
                last_line_byte_pos: cells.last_line_byte_pos,
                // The row's end, not the last position it drew: see
                // `TailFillInput::row_end_byte`.
                row_end_byte: row_end.map_or(line_end_byte, |end| end.position),
            }) {
                push_span_with_map(
                    &mut line_spans,
                    &mut line_view_map,
                    " ".repeat(remaining_cols),
                    fill.style,
                    fill.source_byte,
                );
            }
        }

        // Fill remaining width with current_line_bg for cursor line highlighting.
        // Add the span directly (not via push_span_with_map) to avoid extending
        // line_view_map, which would break mouse click byte mapping.
        if cursor_line_active && remaining_cols > 0 {
            line_spans.push(Span::styled(
                " ".repeat(remaining_cols),
                Style::default().theme_bg(theme, "editor.current_line_bg"),
            ));
        }

        view_line_mappings.push(build_view_line_mapping(
            current_view_line,
            &line_view_map,
            gutter_width,
            line_end_byte,
            row_end,
        ));

        lines.push(Line::from(line_spans));

        // Detect the trailing empty ViewLine produced by ViewLineIterator
        // when at_buffer_end is true: empty content, no newline,
        // line_start == AfterSourceNewline.  This is a visual display aid,
        // not an actual content line — don't update last_line_end for it
        // (same policy as the implicit empty line rendered below).
        let is_iterator_trailing_empty = line_content.is_empty()
            && !line_has_newline
            && line_start_type == LineStart::AfterSourceNewline;
        if is_iterator_trailing_empty {
            trailing_empty_line_rendered = true;
        }

        // Update last_line_end and check for cursor on newline BEFORE the break check.
        // This ensures the last visible line's metadata is captured.
        //
        // end_x is the cursor position after the last visible character.
        let end_x = match row_text_end_x {
            // A rendered line-ending indicator adds view-map cells for the
            // newline byte itself; step back over them so the end-of-line
            // cursor lands on the indicator, not past it.
            Some(x) => x
                .saturating_add(1)
                .saturating_sub(cells.newline_indicator_cols as u16),
            // No source cell, so the row's text ends where text begins.
            None => gutter_width as u16,
        };
        let line_len_chars = line_content.chars().count();

        // A plugin's virtual row is no more the buffer's last content line
        // than the iterator's trailing empty one, and for a sharper reason:
        // it is rendered from an *injected* newline, so standing as
        // `last_line_end` it makes a buffer with no trailing newline of its
        // own look newline-terminated. The implicit empty line that only a
        // final newline can have is then drawn below it — and takes the caret
        // of a cursor sitting at the buffer end, which is how deleting the `a`
        // of a `- a` in markdown compose (a list hangs a virtual row under it)
        // threw the caret two rows down and to the left edge.
        //
        // Read off the mapping just pushed for this row, so "virtual" means
        // here exactly what it means to `move_visual_line`.
        let is_plugin_virtual_row = view_line_mappings
            .last()
            .is_some_and(|m: &ViewLineMapping| m.is_plugin_virtual);

        // Don't update last_line_end for the iterator's trailing empty
        // line — it's a display aid, not actual content.
        if !is_iterator_trailing_empty && !is_plugin_virtual_row {
            last_line_end = Some(LastLineEnd {
                pos: (end_x, current_row),
                terminated_with_newline: line_has_newline,
            });
        }

        if line_has_newline && line_len_chars > 0 {
            let newline_idx = line_len_chars.saturating_sub(1);
            if let Some(Some(src_newline)) = line_char_source_bytes.get(newline_idx) {
                if *src_newline == primary_cursor_position {
                    // Cursor position now includes gutter width (consistent with main cursor tracking).
                    // For empty lines (just newline), cursor should be at gutter width (after gutter);
                    // for lines with content, cursor on newline should be after the content
                    // (end_x already includes the gutter, via row_text_end_x).
                    // A virtual-space cursor sits `primary_virtual_cols`
                    // further right of the content end.
                    let vcols = selection.primary_virtual_cols as u16;
                    if line_len_chars == 1 {
                        cursor.force(gutter_width as u16 + vcols, current_row);
                    } else {
                        cursor.force(end_x + vcols, current_row);
                    }
                }
            }
        }

        // Bidi: a caret at the logical end of an RTL paragraph's row sits
        // at the text's visual (left) end, not after its last screen cell.
        if let (Some(br), Some(eol)) = (&bidi_row, bidi_eol_byte) {
            if para_rtl && eol == primary_cursor_position && cursor.found && cursor.y == current_row
            {
                // A drawn line-ending indicator carries the byte itself and
                // was reordered to the visual end; otherwise use the padding
                // cell next to the text.
                let x = line_view_map
                    .iter()
                    .enumerate()
                    .skip(content_map_start)
                    .find(|(_, b)| **b == Some(eol))
                    .map(|(x, _)| x as u16)
                    .unwrap_or(br.eol_x);
                cursor.force(x, current_row);
            }
        }

        if lines_rendered >= visible_line_count {
            break;
        }
    }

    // Implicit trailing empty line (when the last content line ended
    // with a newline) and its `ViewLineMapping` fallback — see
    // `trailing::render_implicit_trailing_line` for the contract.
    let post_rows = PostRowContext {
        state,
        margin,
        theme,
        render_area,
        gutter_width,
        decorations,
        cursor_line_start_byte,
        primary_cursor_position,
        primary_virtual_cols: selection.primary_virtual_cols,
        byte_offset_mode,
        show_line_numbers,
        highlight_current_line,
        is_active,
        visible_line_count,
        trailing_empty_line_rendered,
        terminal_bg: effective_editor_bg == Color::Reset,
    };
    render_implicit_trailing_line(
        last_line_end.as_ref(),
        &post_rows,
        &mut PostRowAccumulator {
            lines: &mut lines,
            view_line_mappings: &mut view_line_mappings,
            lines_rendered: &mut lines_rendered,
            cursor_screen_x: &mut cursor.x,
            cursor_screen_y: &mut cursor.y,
            have_cursor: &mut cursor.found,
        },
    );

    // Pad the bottom of the viewport with `~` markers on the post-EOF
    // background (the effective editor background unless the theme names a
    // post-EOF shade of its own).
    fill_eof_rows(
        &mut lines,
        theme,
        render_area,
        show_tilde,
        effective_editor_bg,
        EofGutter::of(&post_rows).as_ref(),
    );

    LineRenderOutput {
        lines,
        // Clamp to the render area so a far-right virtual-space cursor can't
        // place the hardware cursor into a neighboring split.
        cursor: cursor
            .found
            .then_some((cursor.x.min(render_area.width.saturating_sub(1)), cursor.y)),
        last_line_end,
        content_lines_rendered: lines_rendered,
        view_line_mappings,
        primary_cursor_painted: cursor.painted,
    }
}

/// Fill the content area with default gutter/editor theme info so the
/// theme inspector has an answer for cells the per-cell pass never touches.
pub(super) fn prefill_cell_theme_map(
    cell_theme_map: &mut [crate::app::types::CellThemeInfo],
    screen_width: u16,
    render_area: Rect,
    gutter_width: usize,
) {
    if screen_width == 0 {
        return;
    }
    let gutter_info = crate::app::types::CellThemeInfo {
        fg_key: Some("editor.line_number_fg".into()),
        bg_key: Some("editor.line_number_bg".into()),
        region: "Line Numbers".into(),
        syntax_category: None,
    };
    let content_info = crate::app::types::CellThemeInfo {
        fg_key: Some("editor.fg".into()),
        bg_key: Some("editor.bg".into()),
        region: "Editor Content".into(),
        syntax_category: None,
    };
    let sw = screen_width as usize;
    for row in render_area.y..render_area.y + render_area.height {
        for col in render_area.x..render_area.x + render_area.width {
            let idx = row as usize * sw + col as usize;
            if let Some(cell) = cell_theme_map.get_mut(idx) {
                *cell = if col < render_area.x + gutter_width as u16 {
                    gutter_info.clone()
                } else {
                    content_info.clone()
                };
            }
        }
    }
}

/// Style for the software cursor indicator cell.
fn cursor_indicator_style(theme: &Theme, is_active: bool) -> Style {
    if is_active {
        Style::default()
            .theme_fg(theme, "editor.fg")
            .theme_bg(theme, "editor.bg")
            .add_modifier(Modifier::REVERSED)
    } else {
        Style::default()
            .theme_fg(theme, "editor.fg")
            .theme_bg(theme, "editor.inactive_cursor")
    }
}

/// Inputs for the cursor/indicator pass on a line without a trailing newline.
struct LineEndCursorInput<'a> {
    view_line: &'a ViewLine,
    selection: &'a SelectionContext,
    buffer_len: usize,
    theme: &'a Theme,
    is_active: bool,
    primary_cursor_by_terminal: bool,
    gutter_width: usize,
    left_col: usize,
    /// Visual column after the last processed character.
    col_offset: usize,
    /// Row to place the cursor on, when already known (see call site).
    seg_y: Option<u16>,
    /// On a right-to-left row padded to the pane's width: the index of the
    /// padding span, whose last cell (next to the text's visual end) is
    /// where the line-end indicator goes, as appending it would land past
    /// the row's edge.
    rtl_pad_span: Option<usize>,
}

/// On a line that doesn't end with `\n`, place the cursor when it sits
/// *after* the last character, and append the software cursor indicator
/// when the hardware cursor won't be drawn there.
fn place_line_end_cursor(
    input: &LineEndCursorInput<'_>,
    cursor: &mut CursorTracker,
    line_spans: &mut Vec<Span<'static>>,
    line_view_map: &mut Vec<Option<usize>>,
) {
    let line_content: &str = &input.view_line.text;
    let line_char_source_bytes = &input.view_line.char_source_bytes;
    let cursor_positions = &input.selection.cursor_positions;
    let primary_cursor_position = input.selection.primary_cursor_position;

    let line_len_chars = line_content.chars().count();

    // Map view positions to buffer positions using per-line char_source_bytes
    let last_char_idx = line_len_chars.saturating_sub(1);
    let after_last_char_idx = line_len_chars;

    let last_char_buf_pos = line_char_source_bytes.get(last_char_idx).copied().flatten();
    let after_last_char_buf_pos = line_char_source_bytes
        .get(after_last_char_idx)
        .copied()
        .flatten();

    let expected_after_pos = last_char_buf_pos.map(|p| p + 1).unwrap_or(input.buffer_len);
    let cursor_at_end = cursor_positions.iter().any(|&pos| {
        // Cursor is "at end" only if it's AFTER the last character, not ON it.
        // A cursor ON the last character should render on that character (handled in cell pass).
        let matches_after = after_last_char_buf_pos.is_some_and(|bp| pos == bp);
        // Fallback: when there's no mapping after last char (EOF), check if cursor is after last char.
        // The fallback should match the position that would be "after" if there was a mapping.
        // For empty lines with no source mappings (e.g. trailing empty line after final '\n'),
        // the expected position is buffer.len() (EOF), not 0.
        let matches_fallback = after_last_char_buf_pos.is_none() && pos == expected_after_pos;

        matches_after || matches_fallback
    });
    if !cursor_at_end {
        return;
    }

    // Primary cursor is at end only if AFTER the last char, not ON it
    let is_primary_at_end = after_last_char_buf_pos.is_some_and(|bp| bp == primary_cursor_position)
        || (after_last_char_buf_pos.is_none() && primary_cursor_position >= input.buffer_len);

    // Virtual space: columns past the content end that the end-of-line
    // cursor(s) sit at. Shifts the hardware cursor and pads the software
    // indicator out to the cursor's real on-screen column.
    let end_byte = after_last_char_buf_pos.unwrap_or(expected_after_pos);
    let virtual_pad = input
        .selection
        .virtual_cols_at
        .get(&end_byte)
        .copied()
        .unwrap_or(0);

    // Track cursor position for primary cursor
    if let Some(seg_y) = input.seg_y {
        if is_primary_at_end {
            // Cursor position includes gutter width (consistent with main cursor tracking).
            // For empty lines, cursor is at gutter width (right after gutter);
            // for non-empty lines without newline, cursor is after the last visible character.
            let x = if line_len_chars == 0 {
                input.gutter_width as u16
            } else {
                // col_offset is the visual column after the last character.
                // Subtract left_col to get the screen position after horizontal scroll.
                input.gutter_width as u16 + input.col_offset.saturating_sub(input.left_col) as u16
            };
            cursor.force(x + input.selection.primary_virtual_cols as u16, seg_y);
        }
    }

    // Every cursor here the terminal does not draw gets the indicator: the
    // secondaries always, the primary unless the hardware cursor draws it.
    //
    // A primary on a virtual line below the buffer's end has this byte but is
    // drawn rows further down (`caret_cell` floats it there), so its block is
    // not drawn here: the paint marks the caret's own cell instead.
    let primary_floats_below =
        is_primary_at_end && input.selection.primary_virtual_lines > 0 && input.is_active;
    let should_add_indicator = !primary_floats_below
        && (!input.is_active || !input.primary_cursor_by_terminal || !is_primary_at_end);
    if should_add_indicator && is_primary_at_end && input.is_active {
        cursor.painted = true;
    }
    if should_add_indicator {
        if let Some(i) = input.rtl_pad_span {
            if let Some(pad) = line_spans
                .get(i)
                .filter(|s| !s.content.is_empty() && s.content.chars().all(|c| c == ' '))
            {
                // The padding's last cell becomes the indicator; the map
                // keeps its width, so nothing after it moves.
                let pad_len = pad.content.chars().count();
                let pad_style = pad.style;
                let indicator = Span::styled(
                    " ".to_string(),
                    cursor_indicator_style(input.theme, input.is_active),
                );
                line_spans[i] = Span::styled(" ".repeat(pad_len - 1), pad_style);
                line_spans.insert(i + 1, indicator);
            }
            return;
        }
        if virtual_pad > 0 {
            push_span_with_map(
                line_spans,
                line_view_map,
                " ".repeat(virtual_pad),
                Style::default(),
                None,
            );
        }
        push_span_with_map(
            line_spans,
            line_view_map,
            " ".to_string(),
            cursor_indicator_style(input.theme, input.is_active),
            None,
        );
    }
}

/// Scan a rendered line's view map for the primary cursor and the line's
/// last visible cell.
///
/// When the cursor byte falls inside a concealed range (e.g. syntax markers
/// hidden by compose-mode plugins), no view-map entry will exactly match
/// `primary_cursor_position`.  In that case we fall back to the nearest
/// visible byte that is >= the cursor byte on the same line — this keeps
/// the cursor visible for the one frame between cursor movement and the
/// plugin's conceal-refresh response.
///
/// The fallback is gated by `is_on_cursor_line` so that lines below the
/// cursor don't snap a phantom cursor onto themselves when the cursor's
/// own line is offscreen (issue #1965: mouse-wheel scroll past the
/// cursor drew a phantom cursor at the top of the new viewport).
///
/// Returns the x of the last visible cell, if any.
#[allow(clippy::too_many_arguments)]
fn locate_cursor_in_view_map(
    line_view_map: &[Option<usize>],
    primary_cursor_position: usize,
    cursor_line_start_byte: usize,
    cursor_line_end_byte: usize,
    // One byte past the last character this row drew, when the row ends on a
    // content character. That position is the row's own — it is where `End`
    // goes — whether no cell carries it (the wrap consumed the separator) or
    // the row below draws it as its first character (a `contested` end).
    row_end: Option<RowEnd>,
    // Where that position is drawn on a right-to-left row, whose text ends on
    // the left (`BidiRow::eol_x`). `None` on a left-to-right row: there it is
    // one cell past the row's last.
    rtl_row_end_x: Option<u16>,
    // The primary cursor's goal column (`Cursor::sticky_column`) and the width
    // of the gutter the row was drawn after: together they say whether a
    // cursor on a contested end is still aiming past this row's last
    // character, and so whether the caret belongs here or on the row below.
    goal_column: Option<GoalColumn>,
    gutter_width: usize,
    is_on_cursor_line: bool,
    current_row: u16,
    cursor: &mut CursorTracker,
) -> Option<u16> {
    let mut nearest_fallback: Option<(u16, usize)> = None; // (screen_x, byte_distance)
    let mut last_visible_x: Option<u16> = None;
    // Whether this row draws any byte of the cursor's own logical line.
    let mut row_draws_cursor_line = false;
    for (screen_x, source_offset) in line_view_map.iter().enumerate() {
        if let Some(src) = source_offset {
            // Exact match: cursor byte is visible
            if *src == primary_cursor_position {
                cursor.place(screen_x as u16, current_row);
            }
            // Track nearest visible byte >= cursor position for fallback
            if !cursor.found && *src >= primary_cursor_position {
                let dist = *src - primary_cursor_position;
                if nearest_fallback.is_none_or(|(_, best)| dist < best) {
                    nearest_fallback = Some((screen_x as u16, dist));
                }
            }
            if (cursor_line_start_byte..cursor_line_end_byte).contains(src) {
                row_draws_cursor_line = true;
            }
            last_visible_x = Some(screen_x as u16);
        }
    }
    // Fallback: cursor byte was concealed — snap to nearest visible byte.
    //
    // Gated so a row that has nothing to do with the cursor cannot snap a
    // phantom onto itself when the cursor's own line is offscreen (#1965).
    //
    // `is_on_cursor_line` asks whether the row STARTS inside the cursor's
    // logical line, which a conceal spanning a newline breaks: compose mode's
    // reflow draws a paragraph's source lines as one row, so the row that holds
    // the cursor's bytes starts in the line above and the gate reads false —
    // leaving the caret undrawn wherever it sat in a byte no cell claims, which
    // is every byte inside a join and the space a row break lands on. Asking
    // instead whether the row DRAWS any of that line answers the same question
    // where a row and a logical line still coincide, and keeps answering it
    // when they do not. No wider for the phantom case: a row drawing none of
    // the cursor's line cannot claim the cursor either way.
    // The position just past this row's last character sits one cell to its
    // right, or at the text's left end on a right-to-left row. Claimed ahead
    // of the nearest-visible fallback, which would hand it to the row below —
    // the caret jumping a line when `End` goes there.
    //
    // A contested end is the row below's first character too, so this row
    // takes it only for a cursor whose goal column is at or past this row's
    // own end column — the column `End` and a click past the row's content
    // leave the cursor aiming at. The row's end column is one past its last
    // cell, counted from the start of its content (the gutter is drawn before
    // it, and a row with a contested end was soft-wrapped, which is never
    // horizontally scrolled). Below that column the cursor walked onto the row
    // below, which draws the byte: `Home`, a click, a `Left` step.
    if !cursor.found
        && row_end.is_some_and(|end| {
            end.position == primary_cursor_position
                && (!end.contested
                    || last_visible_x.is_some_and(|x| {
                        let end_col = (x as usize + 1).saturating_sub(gutter_width);
                        goal_column.is_some_and(|goal| goal.is_past_content_end(end_col))
                    }))
        })
        && (is_on_cursor_line || row_draws_cursor_line)
    {
        if let Some(x) = last_visible_x {
            cursor.place(rtl_row_end_x.unwrap_or(x.saturating_add(1)), current_row);
        }
    }
    if let Some((fallback_x, _)) = nearest_fallback {
        if is_on_cursor_line || row_draws_cursor_line {
            cursor.place(fallback_x, current_row);
        }
    }
    last_visible_x
}

/// Right-align an inline diagnostic message after the line's content.
/// No-op when there isn't room for a meaningful amount of text.
#[allow(clippy::too_many_arguments)]
fn append_inline_diagnostic(
    message: &str,
    diag_style: &Style,
    content_width: usize,
    cursor_line_active: bool,
    current_line_bg: Style,
    rendered_cols: &mut usize,
    line_spans: &mut Vec<Span<'static>>,
    line_view_map: &mut Vec<Option<usize>>,
) {
    let available = content_width.saturating_sub(*rendered_cols);
    let gap = 2usize;
    let min_text = 10usize;
    if available <= gap + min_text {
        return;
    }

    // Truncate message to fit, by display columns: a CJK message takes two
    // columns a char, so counting chars pushed it past the edge.
    use crate::primitives::display_width::{prefix_within_cols, str_width};
    let max_cols = available - gap;
    let display: String = if str_width(message) > max_cols {
        // Cut per *cluster*, the unit the gate above and the renderer both
        // measure in. Summing `char_width` over `chars()` instead counts a
        // cluster at what its codepoints add up to, which is a different
        // number for every glyph built from several of them: `⚠️` is
        // `U+26A0` (1) + `U+FE0F` (0) by codepoint and two cells on the
        // screen, so a message of them came back at half its width and ran
        // past the edge it was being cut to fit inside (issue #3956). It
        // could also stop between a base character and the selector or marks
        // sharing its cell, cutting a glyph in half. `prefix_within_cols`
        // leaves a straddling cluster out whole; the `…` is inside the
        // budget, so the result is never wider than `max_cols`.
        let budget = max_cols.saturating_sub(1);
        format!("{}…", prefix_within_cols(message, budget).0)
    } else {
        message.to_string()
    };
    let display_width = str_width(&display);

    // Right-align: fill gap between code and diagnostic text
    let padding = available.saturating_sub(display_width);
    if padding > 0 {
        let pad_style = if cursor_line_active {
            current_line_bg
        } else {
            Style::default()
        };
        push_span_with_map(
            line_spans,
            line_view_map,
            " ".repeat(padding),
            pad_style,
            None,
        );
        *rendered_cols += padding;
    }

    // Apply current line background to diagnostic text when on cursor line
    let effective_diag_style = if cursor_line_active && diag_style.bg.is_none() {
        diag_style.patch(current_line_bg)
    } else {
        *diag_style
    };
    push_span_with_map(
        line_spans,
        line_view_map,
        display,
        effective_diag_style,
        None,
    );
    *rendered_cols += display_width;
}

/// One byte past the last character a row drew, when the row ends on a content
/// character: the row's own end position, where `End` goes.
///
/// A row ends on a content character whenever the wrap that ended it consumed a
/// separator — which is what a compose-mode soft break does with the space it
/// fell on. The position past that character is then the separator's own, drawn
/// by nobody.
///
/// A wrap can also split a run with no whitespace in it at all — CJK text, a
/// long URL, an unbreakable token — and there the byte past the last character
/// is the first character of the NEXT row, which that row draws. The position
/// is still this row's end, but the two rows now claim one byte between them
/// and only the cursor's goal column says which of them shows the caret: that
/// end is `contested`. The two cases are told apart by the byte itself: a
/// consumed separator is whitespace, the next row's first character is not.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct RowEnd {
    /// One byte past the row's last character.
    position: usize,
    /// Whether the row below draws that byte as its first character.
    contested: bool,
}

fn row_end(view_line: &ViewLine, buffer: &crate::model::buffer::Buffer) -> Option<RowEnd> {
    // `char_source_bytes` is indexed by character of `text` (its length is
    // `text.chars().count()`), so the index of the last mapped byte is the
    // index of its character.
    let (idx, byte) = view_line
        .char_source_bytes
        .iter()
        .enumerate()
        .rev()
        .find_map(|(idx, m)| m.map(|byte| (idx, byte)))?;
    let ch = view_line
        .text
        .chars()
        .nth(idx)
        .filter(|c| !c.is_whitespace())?;
    let position = byte + ch.len_utf8();
    Some(RowEnd {
        position,
        contested: position < buffer.len() && !byte_at_is_whitespace(buffer, position),
    })
}

/// Whether the buffer's character at `pos` is whitespace. `pos` must be a
/// character boundary; the width is read from the leading byte so a slice that
/// ends mid-character cannot make this fail silently.
fn byte_at_is_whitespace(buffer: &crate::model::buffer::Buffer, pos: usize) -> bool {
    let lead = match buffer.slice_bytes(pos..pos.saturating_add(1)).first() {
        Some(b) => *b,
        None => return false,
    };
    let width = match lead {
        0x00..=0x7F => 1,
        0xC0..=0xDF => 2,
        0xE0..=0xEF => 3,
        0xF0..=0xF7 => 4,
        _ => return false,
    };
    let bytes = buffer.slice_bytes(pos..pos.saturating_add(width));
    std::str::from_utf8(&bytes)
        .ok()
        .and_then(|text| text.chars().next())
        .is_some_and(char::is_whitespace)
}

/// The byte a click past the end of `view_line`'s content lands on: the
/// row's newline, or the position just after its last character. A virtual
/// row with no source bytes inherits `prev_line_end_byte`, the previous
/// row's, so cursor movement through it lands at a valid source position.
fn row_line_end_byte(view_line: &ViewLine, prev_line_end_byte: usize, buffer_len: usize) -> usize {
    if view_line.ends_with_newline {
        // Position ON the newline - find the last source byte (the newline's position)
        view_line
            .char_source_bytes
            .iter()
            .rev()
            .find_map(|m| *m)
            .unwrap_or(prev_line_end_byte)
    } else if let Some((char_idx, &Some(last_byte_start))) = view_line
        .char_source_bytes
        .iter()
        .enumerate()
        .rev()
        .find(|(_, m)| m.is_some())
    {
        // Position AFTER the last character - find last source byte and add char length
        if let Some(last_char) = view_line.text.chars().nth(char_idx) {
            last_byte_start + last_char.len_utf8()
        } else {
            last_byte_start
        }
    } else if matches!(view_line.line_start, LineStart::AfterSourceNewline)
        && prev_line_end_byte + 2 >= buffer_len
    {
        // Trailing empty line after the final source newline.
        // The cursor on this line lives at buffer_len.
        buffer_len
    } else {
        // Virtual row with no source bytes (e.g. table border from conceals).
        // Inherit line_end_byte from the previous row so cursor movement
        // through virtual rows lands at a valid source position.
        prev_line_end_byte
    }
}

/// Build the mouse-click/cursor-movement mapping for a rendered row.
fn build_view_line_mapping(
    view_line: &ViewLine,
    line_view_map: &[Option<usize>],
    gutter_width: usize,
    line_end_byte: usize,
    row_end: Option<RowEnd>,
) -> ViewLineMapping {
    // Split by who draws the row's end position: nobody (`end_exclusive`) or
    // the row below, as its first character (`contested_end`). Both are the
    // row's own end; they differ only in whether another row has a claim on
    // the byte, and so in what it takes for this row to show the caret there.
    let row_end = row_end.filter(|end| end.position != line_end_byte);
    let end_exclusive = row_end.filter(|end| !end.contested).map(|end| end.position);
    let contested_end = row_end.filter(|end| end.contested).map(|end| end.position);

    // Content mapping starts after the gutter
    let content_map = if line_view_map.len() >= gutter_width {
        line_view_map[gutter_width..].to_vec()
    } else {
        Vec::new()
    };

    // Mark plugin-injected virtual rows so `move_visual_line` can
    // skip them.  Both the first row (AfterInjectedNewline) and any
    // wrap continuations (AfterBreak whose content has no source
    // bytes) belong to the virtual line.
    let is_plugin_virtual = matches!(view_line.line_start, LineStart::AfterInjectedNewline)
        || (matches!(view_line.line_start, LineStart::AfterBreak)
            && !view_line.char_source_bytes.iter().any(|b| b.is_some()));

    ViewLineMapping {
        visual_to_char: (0..content_map.len()).collect(),
        char_source_bytes: content_map,
        line_end_byte,
        is_plugin_virtual,
        virtual_text: view_line.virtual_text,
        end_exclusive,
        contested_end,
    }
}
