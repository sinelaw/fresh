//! Token / line stream transforms used by the view pipeline.
//!
//! This module contains four independent passes:
//! - `apply_wrapping_transform` — hard + soft wrap by display width
//! - `apply_soft_breaks` — inject breaks at plugin-requested positions
//! - `apply_conceal_ranges` — conceal or replace byte ranges in Text tokens
//! - `inject_virtual_lines` — inject `LineAbove` / `LineBelow` virtual text
//!
//! None of these depend on any shared render-time "mega struct".

use super::style::{create_wrapped_virtual_lines, token_style_from_ratatui};
use crate::primitives::display_width::str_width;
use crate::state::EditorState;
use crate::view::soft_break::SoftBreakRender;
use crate::view::theme::Theme;
use crate::view::ui::view_pipeline::{LineStart, ViewLine};
use crate::view::virtual_text::VirtualTextPosition;
use crate::view::wrap_machine::{WrapMachine, WrapRule};
use fresh_core::api::{ViewTokenStyle, ViewTokenWire, ViewTokenWireKind, VirtualLineTextOverlay};
use std::collections::{HashMap, HashSet};

/// Wrap tokens to fit within `content_width` columns (accounting for a leading
/// gutter on the first visual line), emitting `Break` tokens where rows end.
///
/// A thin driver over [`WrapMachine`], which owns the wrap rule. Splitting the
/// decision (there) from the token splicing (here) is what lets the row index
/// read the same run for its boundaries — see the `wrap_machine` module docs.
/// Production code calls [`apply_wrapping_transform_from`] directly.
#[cfg(test)]
pub(crate) fn apply_wrapping_transform(
    tokens: Vec<ViewTokenWire>,
    content_width: usize,
    gutter_width: usize,
    hanging_indent: bool,
) -> Vec<ViewTokenWire> {
    apply_wrapping_transform_from(
        tokens,
        content_width,
        gutter_width,
        hanging_indent,
        crate::primitives::visual_layout::TAB_WIDTH,
        None,
    )
}

/// As [`apply_wrapping_transform`], resuming from a previous row's carry.
///
/// `carry` is `Some` when the caller starts mid-line — the renderer beginning at
/// a viewport anchor rather than at the logical line's start. Resuming with the
/// row's carry is what makes that produce the same rows the line-start build
/// would have; see `wrap_machine::RowCarry`.
pub(crate) fn apply_wrapping_transform_from(
    tokens: Vec<ViewTokenWire>,
    content_width: usize,
    gutter_width: usize,
    hanging_indent: bool,
    tab_size: usize,
    carry: Option<crate::view::wrap_machine::RowCarry>,
) -> Vec<ViewTokenWire> {
    let rule = WrapRule::Word {
        content_width,
        gutter_width,
        hanging_indent,
        tab_size,
    };
    // Guard against a pane too narrow to wrap in, which would otherwise produce
    // one `Break` per character.
    if rule.is_degenerate() {
        return tokens;
    }
    match carry {
        Some(carry) => WrapMachine::run_from(tokens, rule, carry).tokens,
        None => WrapMachine::run(tokens, rule).tokens,
    }
}

/// Terminal-grid wrap: break at **exact column boundaries** every `cols`
/// columns, the way the live PTY grid lays out its rows (fresh#2649).
///
/// Differs from [`apply_wrapping_transform`] in the rule, not the plumbing: no
/// word-boundary preference, no gutter or hanging indent, and ANSI-aware so
/// zero-width escapes never trigger a break. Both drive the same machine, so the
/// renderer and the scroll math cannot disagree about where a grid row ends —
/// the divergence that made scroll-back stick.
pub(crate) fn apply_grid_wrapping_transform(
    tokens: Vec<ViewTokenWire>,
    cols: usize,
) -> Vec<ViewTokenWire> {
    if cols == 0 {
        return tokens;
    }
    WrapMachine::run(tokens, WrapRule::Grid { cols }).tokens
}

/// Apply soft breaks to a token stream.
///
/// Walks tokens with a sorted break list. A break at a position:
/// - on a Space token: replaces it with Newline + the continuation indent
/// - anywhere else: inserts Newline + the continuation indent before that byte,
///   splitting the Text token it lands inside if it is not already at a token
///   boundary
///
/// That last case is what lets a caller break a run with no space in it — a
/// bare URL, a long path — at a chosen column. The characters of a Text token
/// all share the token's start `source_offset`, so a mid-token break used to
/// match nothing and silently do nothing, leaving the run to the renderer's own
/// wrap, which folds it to column zero with none of the caller's framing or
/// indentation. Splitting mirrors what `apply_conceal_ranges` already does for
/// ranges landing inside a token; each piece keeps the token's style, so
/// highlighting survives the break.
///
/// The continuation indent is `indent` columns wide. A break carrying a
/// [`SoftBreakRender::prefix`] draws that glyph run at the head of those
/// columns and pads the rest with Spaces; without one the whole indent is
/// Spaces, as it always was. The prefix never widens the row — the manager
/// grew `indent` to fit it at insert time — so the columns a measurement-only
/// caller computes from `indent` alone still match what gets drawn.
///
/// Tokens without source_offset (injected/virtual) pass through unchanged.
pub(crate) fn apply_soft_breaks(
    tokens: Vec<ViewTokenWire>,
    soft_breaks: &[SoftBreakRender],
) -> Vec<ViewTokenWire> {
    if soft_breaks.is_empty() {
        return tokens;
    }

    let mut output = Vec::with_capacity(tokens.len() + soft_breaks.len() * 2);
    let mut break_idx = 0;

    // Newline + the break's continuation indent: a prefix at its head when the
    // break carries one, spaces for the rest of the columns.
    fn push_break(output: &mut Vec<ViewTokenWire>, brk: &SoftBreakRender) {
        output.push(ViewTokenWire {
            source_offset: None,
            kind: ViewTokenWireKind::Newline,
            style: None,
        });
        let mut spaces = brk.indent as usize;
        if let Some((text, style)) = &brk.prefix {
            spaces = spaces.saturating_sub(str_width(text));
            output.push(ViewTokenWire {
                source_offset: None,
                kind: ViewTokenWireKind::Text(text.clone()),
                style: style.map(token_style_from_ratatui),
            });
        }
        for _ in 0..spaces {
            output.push(ViewTokenWire {
                source_offset: None,
                kind: ViewTokenWireKind::Space,
                style: None,
            });
        }
    }

    for token in tokens {
        let offset = match token.source_offset {
            Some(o) => o,
            None => {
                output.push(token);
                continue;
            }
        };

        while break_idx < soft_breaks.len() && soft_breaks[break_idx].position < offset {
            break_idx += 1;
        }

        // A Text token can span several break positions; walk its characters
        // and cut at each. The common case (no break inside) falls through the
        // loop and re-emits the token whole.
        if let ViewTokenWireKind::Text(str_tok) = &token.kind {
            let token_end = offset + str_tok.len();
            if soft_breaks[break_idx..]
                .first()
                .is_some_and(|b| b.position < token_end)
            {
                let mut seg = String::new();
                let mut seg_start = offset;
                let mut byte_idx = 0usize;
                for ch in str_tok.chars() {
                    let pos = offset + byte_idx;
                    if break_idx < soft_breaks.len() && soft_breaks[break_idx].position == pos {
                        if !seg.is_empty() {
                            output.push(ViewTokenWire {
                                source_offset: Some(seg_start),
                                kind: ViewTokenWireKind::Text(std::mem::take(&mut seg)),
                                style: token.style.clone(),
                            });
                        }
                        push_break(&mut output, &soft_breaks[break_idx]);
                        seg_start = pos;
                        break_idx += 1;
                    }
                    seg.push(ch);
                    byte_idx += ch.len_utf8();
                }
                if !seg.is_empty() {
                    output.push(ViewTokenWire {
                        source_offset: Some(seg_start),
                        kind: ViewTokenWireKind::Text(seg),
                        style: token.style.clone(),
                    });
                }
                continue;
            }
        }

        if break_idx < soft_breaks.len() && soft_breaks[break_idx].position == offset {
            let brk = &soft_breaks[break_idx];
            break_idx += 1;

            match &token.kind {
                // The space *is* the break: it is consumed by the row end.
                ViewTokenWireKind::Space => push_break(&mut output, brk),
                _ => {
                    push_break(&mut output, brk);
                    output.push(token);
                }
            }
        } else {
            output.push(token);
        }
    }

    output
}

/// How many times the join estimate is allowed to re-measure. Each pass grows
/// the window, which can bring more joins into view; two passes settle every
/// realistic document (a paragraph's joins are found by the first), and the
/// bound keeps a pathological one — a file that is one joined block — from
/// walking the buffer.
const JOIN_ESTIMATE_PASSES: usize = 2;

/// How many more it is allowed while the window ends on a line hidden whole
/// (a long block compose draws as a picture), which fills no row at all. Each
/// at least doubles the window.
const HIDDEN_ESTIMATE_PASSES: usize = 8;

/// Grow the visible-line estimate by the line breaks the viewport's conceals
/// swallow.
///
/// A conceal whose range covers a newline renders the line below it as part of
/// the line above — the mechanism compose mode reflows a paragraph with. N
/// source lines then fill fewer than N rows, so a token build sized in source
/// lines stops above the viewport's bottom and the frame ends in EOF tildes
/// with the document still going. This counts the swallowed breaks and asks
/// for that many lines more, re-measuring because the extra lines can carry
/// joins of their own.
///
/// Returns `visible_count` unchanged for a non-composing split or an
/// unconcealed buffer: every other conceal in the editor stays inside one
/// line, so nothing else can pay for this query.
pub(crate) fn join_adjusted_visible_count(
    buffer: &crate::model::buffer::Buffer,
    conceals: &crate::view::conceal::ConcealManager,
    marker_list: &fresh_markers::marker::MarkerList,
    cursor_positions: &[usize],
    top_byte: usize,
    visible_count: usize,
    is_compose: bool,
) -> usize {
    if !is_compose || conceals.is_empty() || visible_count == 0 {
        return visible_count;
    }
    let start_line = buffer.get_line_number(top_byte);
    let mut total = visible_count;
    let mut ends_hidden = false;
    for pass in 0..JOIN_ESTIMATE_PASSES + HIDDEN_ESTIMATE_PASSES {
        let was_hidden = ends_hidden;
        let end_byte = buffer
            .line_start_offset(start_line + total)
            .unwrap_or_else(|| buffer.len());
        if end_byte <= top_byte {
            return total;
        }
        let found = conceals.query_viewport(top_byte, end_byte, marker_list, cursor_positions);
        let last_line = buffer.line_start_offset(start_line + total - 1);
        ends_hidden = end_byte < buffer.len()
            && last_line.is_some_and(|last| {
                found.iter().any(|(range, shown)| {
                    shown.is_none() && range.start <= last && range.end >= end_byte
                })
            });
        // Once past the hidden lines, one more pass counts the rows after.
        if pass >= JOIN_ESTIMATE_PASSES && !ends_hidden && !was_hidden {
            return total;
        }
        let swallowed: usize = found
            .iter()
            .map(|(range, _)| {
                let from = buffer.get_line_number(range.start.max(top_byte));
                let to = buffer.get_line_number(range.end.min(end_byte));
                to.saturating_sub(from)
            })
            .sum();
        let grown = visible_count.saturating_add(swallowed);
        if grown <= total {
            return total;
        }
        total = if ends_hidden && pass >= JOIN_ESTIMATE_PASSES {
            grown.max(total.saturating_mul(2))
        } else {
            grown
        };
    }
    total
}

/// A conceal as the token pass reads it: the source range it covers, the
/// text shown instead (`None` hides the range), and styled ranges within
/// that text. Measuring passes hand it bare `(range, replacement)` pairs;
/// drawing hands it the styled triple.
pub(crate) trait ConcealSpan {
    fn range(&self) -> &std::ops::Range<usize>;
    fn replacement(&self) -> Option<&str>;
    fn overlays(&self) -> &[VirtualLineTextOverlay] {
        &[]
    }
}

impl ConcealSpan for (std::ops::Range<usize>, Option<&str>) {
    fn range(&self) -> &std::ops::Range<usize> {
        &self.0
    }
    fn replacement(&self) -> Option<&str> {
        self.1
    }
}

impl ConcealSpan for crate::view::conceal::StyledConceal<'_> {
    fn range(&self) -> &std::ops::Range<usize> {
        &self.0
    }
    fn replacement(&self) -> Option<&str> {
        self.1
    }
    fn overlays(&self) -> &[VirtualLineTextOverlay] {
        self.2
    }
}

/// Which overlay styles the replacement byte at `at`: the last one covering
/// it, as with overlays on source text. `None` when none covers it, so the
/// cell is drawn as a plain replacement is.
fn replacement_overlay_at(overlays: &[VirtualLineTextOverlay], at: usize) -> Option<usize> {
    overlays
        .iter()
        .rposition(|o| (o.start as usize) <= at && at < o.end as usize)
}

fn overlay_token_style(
    overlays: &[VirtualLineTextOverlay],
    idx: Option<usize>,
) -> Option<ViewTokenStyle> {
    let o = &overlays[idx?];
    Some(ViewTokenStyle {
        fg: o.fg.clone(),
        bg: o.bg.clone(),
        bold: o.bold,
        italic: o.italic,
        underline: o.underline,
        dim: false,
    })
}

/// Emit a conceal's replacement text. The first character carries the
/// conceal's start as its source offset (so the cursor and clicks land on
/// the range); the rest is injected text, cut into one token per run of
/// characters under the same overlay.
fn emit_replacement(
    output: &mut Vec<ViewTokenWire>,
    source_start: usize,
    repl: &str,
    overlays: &[VirtualLineTextOverlay],
) {
    let mut chars = repl.char_indices();
    let Some((_, first_ch)) = chars.next() else {
        return;
    };
    output.push(ViewTokenWire {
        source_offset: Some(source_start),
        kind: ViewTokenWireKind::Text(first_ch.to_string()),
        style: overlay_token_style(overlays, replacement_overlay_at(overlays, 0)),
    });
    let mut run = String::new();
    let mut run_overlay: Option<usize> = None;
    for (at, ch) in chars {
        let overlay = replacement_overlay_at(overlays, at);
        if overlay != run_overlay && !run.is_empty() {
            output.push(ViewTokenWire {
                source_offset: None,
                kind: ViewTokenWireKind::Text(std::mem::take(&mut run)),
                style: overlay_token_style(overlays, run_overlay),
            });
        }
        run_overlay = overlay;
        run.push(ch);
    }
    if !run.is_empty() {
        output.push(ViewTokenWire {
            source_offset: None,
            kind: ViewTokenWireKind::Text(run),
            style: overlay_token_style(overlays, run_overlay),
        });
    }
}

/// Apply conceal ranges to a token stream.
///
/// Handles partial token overlap: if a Text token spans bytes that are
/// partially concealed, the token is split at conceal boundaries. Non-text
/// tokens (Space, Newline) are treated as single-byte.
///
/// Tokens without source_offset (injected/virtual) always pass through.
pub(crate) fn apply_conceal_ranges<C: ConcealSpan>(
    tokens: Vec<ViewTokenWire>,
    conceal_ranges: &[C],
) -> Vec<ViewTokenWire> {
    if conceal_ranges.is_empty() {
        return tokens;
    }

    let mut output = Vec::with_capacity(tokens.len());
    let mut emitted_replacements: HashSet<usize> = HashSet::new();

    // Sort a parallel index by `range.start` so the concealment lookup can
    // be a monotonic cursor instead of a per-byte linear scan. Conceals
    // rarely overlap (typically markdown syntax markers); the cursor walks
    // the sorted list as tokens advance through source bytes.
    let mut sorted: Vec<usize> = (0..conceal_ranges.len()).collect();
    sorted.sort_by_key(|&i| conceal_ranges[i].range().start);
    let mut conceal_cursor: usize = 0;

    // Advance `conceal_cursor` past ranges ending before `byte_offset`,
    // then check if the current range contains `byte_offset`. Returns the
    // *original* conceal index (so `emitted_replacements` keys stay
    // stable). Monotonic: caller must invoke with non-decreasing
    // `byte_offset` within the token stream.
    #[inline]
    fn is_concealed<C: ConcealSpan>(
        conceal_ranges: &[C],
        sorted: &[usize],
        cursor: &mut usize,
        byte_offset: usize,
    ) -> Option<usize> {
        while *cursor < sorted.len() && conceal_ranges[sorted[*cursor]].range().end <= byte_offset {
            *cursor += 1;
        }
        let orig_idx = sorted.get(*cursor).copied()?;
        let range = conceal_ranges[orig_idx].range();
        (range.start <= byte_offset && byte_offset < range.end).then_some(orig_idx)
    }

    for token in tokens {
        let offset = match token.source_offset {
            Some(o) => o,
            None => {
                output.push(token);
                continue;
            }
        };

        match &token.kind {
            ViewTokenWireKind::Text(text) => {
                let mut current_byte = offset;
                let mut visible_start: Option<usize> = None;
                let mut visible_chars = String::new();

                for ch in text.chars() {
                    let ch_len = ch.len_utf8();

                    if let Some(cidx) =
                        is_concealed(conceal_ranges, &sorted, &mut conceal_cursor, current_byte)
                    {
                        if !visible_chars.is_empty() {
                            output.push(ViewTokenWire {
                                source_offset: visible_start,
                                kind: ViewTokenWireKind::Text(std::mem::take(&mut visible_chars)),
                                style: token.style.clone(),
                            });
                            visible_start = None;
                        }

                        // Emit replacement text once per conceal range.
                        // Split into first-char (with source_offset for cursor/click
                        // positioning) and remaining chars (with None source_offset).
                        if let Some(repl) = conceal_ranges[cidx].replacement() {
                            if emitted_replacements.insert(cidx) {
                                emit_replacement(
                                    &mut output,
                                    conceal_ranges[cidx].range().start,
                                    repl,
                                    conceal_ranges[cidx].overlays(),
                                );
                            }
                        }
                    } else {
                        if visible_start.is_none() {
                            visible_start = Some(current_byte);
                        }
                        visible_chars.push(ch);
                    }

                    current_byte += ch_len;
                }

                if !visible_chars.is_empty() {
                    output.push(ViewTokenWire {
                        source_offset: visible_start,
                        kind: ViewTokenWireKind::Text(visible_chars),
                        style: token.style.clone(),
                    });
                }
            }
            ViewTokenWireKind::Space | ViewTokenWireKind::Newline | ViewTokenWireKind::Break => {
                if let Some(cidx) =
                    is_concealed(conceal_ranges, &sorted, &mut conceal_cursor, offset)
                {
                    // Concealed single-byte token.  If the conceal
                    // range carries a `replacement`, we still need
                    // to emit it — the Text branch above does this
                    // via `emitted_replacements`, and dropping the
                    // token here without doing the same was a real
                    // bug: e.g. flash plugin labels overlay the
                    // next char after each match, and when that
                    // next char is a space the renderer used to
                    // eat the cell entirely (label letter never
                    // shown, surrounding text shifted left).
                    if let Some(repl) = conceal_ranges[cidx].replacement() {
                        if emitted_replacements.insert(cidx) {
                            emit_replacement(
                                &mut output,
                                conceal_ranges[cidx].range().start,
                                repl,
                                conceal_ranges[cidx].overlays(),
                            );
                        }
                    }
                    // null replacement = hide the byte range; nothing to emit.
                } else {
                    output.push(token);
                }
            }
            ViewTokenWireKind::BinaryByte(_) | ViewTokenWireKind::Marker(_) => {
                if is_concealed(conceal_ranges, &sorted, &mut conceal_cursor, offset).is_some() {
                    // Skip concealed binary byte
                } else {
                    output.push(token);
                }
            }
        }
    }

    output
}

/// Whether this visual row continues the source line above it rather than
/// starting one of its own.
///
/// Two different things cut a source line into rows, and neither ends it: the
/// wrap machine's `Break`, and a plugin *soft break* — which reaches the token
/// stream as an injected `Newline` (`source_offset: None`, see
/// `apply_soft_breaks`) and is how compose mode folds a table cell or a framed
/// code line. Only a newline that came from a source byte ends the line.
///
/// Injected newlines from virtual *lines* are not a case here: those are added
/// by `inject_virtual_lines` itself, downstream of the rows it reads.
fn continues_previous_line(line: &ViewLine) -> bool {
    matches!(
        line.line_start,
        LineStart::AfterBreak | LineStart::AfterInjectedNewline
    )
}

/// End byte of the logical source line whose first visual row is `idx` —
/// the end of its last continuation row, so a `LineAbove` anchored anywhere
/// in a wrapped line still resolves against the whole line.
fn logical_end(source_lines: &[ViewLine], idx: usize) -> Option<usize> {
    let mut end = None;
    for (offset, line) in source_lines[idx..].iter().enumerate() {
        if offset > 0 && !continues_previous_line(line) {
            break;
        }
        if let Some(b) = line.char_source_bytes.iter().rev().find_map(|m| *m) {
            end = Some(b + 1);
        }
    }
    end
}

/// The rows of a build that [`inject_virtual_lines`] has to produce: the
/// first `before` of them lie above the window, which `rows` more fill.
#[derive(Debug, Clone, Copy)]
pub(super) struct RowWindow {
    pub before: usize,
    pub rows: usize,
}

/// The bytes a build covers, hidden ones included: from its top line's start,
/// and to the buffer's end when it reaches it.
#[derive(Debug, Clone, Copy)]
pub(super) struct Covered {
    pub start: usize,
    pub buffer_end: Option<usize>,
}

/// Inject `LineAbove` / `LineBelow` virtual lines into the view line stream.
///
/// `wrap_width` is the viewport's effective content width when soft-wrap is
/// enabled, allowing a virtual line whose text exceeds the row width to be
/// split across multiple visual rows (matching how source lines behave under
/// `line_wrap = true`). Pass `None` to keep virtual lines on a single row.
///
/// With a `window`, only the virtual rows it can show are built: a virtual
/// row above it is left out, and the stream ends once it is full. Returns the
/// stream and how many rows above the window were left out, which the caller
/// takes off its count of rows above the window. A line can carry a great
/// many virtual lines (a comparison hangs every filler row for a change off
/// one line); building them all to draw a screenful took ~60 ms a frame with
/// 50 000. Without a window (the stream is folded after this, which can
/// remove rows) every one is built, as before.
pub(super) fn inject_virtual_lines(
    source_lines: Vec<ViewLine>,
    state: &EditorState,
    theme: &Theme,
    wrap_width: Option<usize>,
    is_compose: bool,
    window: Option<RowWindow>,
    covered: Covered,
) -> (Vec<ViewLine>, usize) {
    // Compose-only lines (markdown_compose's table borders and list spacing)
    // belong only to a Compose-mode split: virtual lines live on the buffer,
    // so a Source-mode split sharing it with a composing sibling would
    // otherwise draw a frame around the raw source. The virtual-text manager
    // keeps them apart and counts and hands them out by `is_compose`.
    let lines = &state.virtual_texts;
    if lines.lines_before(usize::MAX, is_compose) == 0 {
        return (source_lines, 0);
    }

    // Rows built or left out so far, and where the build can stop.
    let mut result = Vec::with_capacity(source_lines.len());
    let mut skipped = 0usize;
    let full_at = window.map(|w| w.before.saturating_add(w.rows));

    // Add the `placement` lines anchored in `[start, end)`: only those the
    // window shows. Each line's count comes from the manager's trees, so the
    // ones above the window — one row each, unwrapped — are left out by
    // count, and those past it never fetched; the rest are fetched by rank.
    // Returns `false` once the window is full.
    let add = |result: &mut Vec<ViewLine>,
               skipped: &mut usize,
               placement: VirtualTextPosition,
               start: usize,
               end: usize|
     -> bool {
        let count = lines.lines_in(placement, is_compose, start, end);
        if count == 0 {
            return true;
        }
        let built = result.len() + *skipped;
        let (skip, limit) = match window {
            Some(w) => {
                let room = full_at.map_or(usize::MAX, |n| n.saturating_sub(built));
                if room == 0 {
                    return false;
                }
                let above = if wrap_width.is_none() {
                    count.min(w.before.saturating_sub(built))
                } else {
                    0
                };
                (above, room)
            }
            None => (0, usize::MAX),
        };
        *skipped += skip;
        for (_, vtext) in lines.lines_window(placement, is_compose, start, end, skip, limit) {
            if full_at.is_some_and(|n| result.len() + *skipped >= n) {
                return false;
            }
            let glyph = vtext.gutter_glyph.as_ref().map(|g| {
                (
                    g.clone(),
                    vtext.gutter_color.unwrap_or(theme.line_number_fg),
                )
            });
            let rows = create_wrapped_virtual_lines(
                &vtext.text,
                vtext.resolved_style(theme),
                wrap_width,
                glyph,
                &vtext.text_overlays,
            );
            result.extend(rows.into_iter().map(|row| ViewLine {
                virtual_text: Some(vtext.id()),
                ..row
            }));
        }
        true
    };

    // `source_lines` are *visual* rows: a wrapped source line arrives as a
    // first row plus one `AfterBreak` continuation per fold. A virtual line
    // belongs above or below the whole source line, not above or below the
    // fold its anchor byte happens to land in — so both passes run against
    // the logical line's byte range, and emit at its first / last visual row.
    //
    // Placing a `LineBelow` at the anchor's own row is what put compose
    // mode's `└─┴─┘` table border directly under the *first* visual row of a
    // wrapped final row, leaving the rest of that row's text below a frame
    // that had already closed.
    let logical_start_of: Vec<Option<usize>> = {
        let mut starts = Vec::with_capacity(source_lines.len());
        let mut current: Option<usize> = None;
        for line in &source_lines {
            let row_start = line.char_source_bytes.iter().find_map(|m| *m);
            if !continues_previous_line(line) {
                current = row_start;
            }
            // A continuation row inherits its line's start; a first row that
            // maps to no source byte (a virtual line already in the stream)
            // contributes none.
            starts.push(current.or(row_start));
        }
        starts
    };

    // Lines hidden whole at the top have no row before them to put the lines
    // below them under: those come first.
    let first_drawn = logical_start_of.iter().find_map(|s| *s);
    let hidden_top_end = match first_drawn {
        Some(b) => state
            .buffer
            .line_start_offset(state.buffer.get_line_number(b)),
        None => covered.buffer_end,
    };
    if let Some(end) = hidden_top_end.filter(|end| *end > covered.start) {
        if !add(
            &mut result,
            &mut skipped,
            VirtualTextPosition::LineBelow,
            covered.start,
            end,
        ) {
            return (result, skipped);
        }
    }

    for (idx, source_line) in source_lines.iter().enumerate() {
        let logical_start = logical_start_of[idx];
        let line_end_byte = source_line
            .char_source_bytes
            .iter()
            .rev()
            .find_map(|m| *m)
            .map(|b| b + 1);
        let is_first_row = !continues_previous_line(source_line);
        let is_last_row = source_lines
            .get(idx + 1)
            .is_none_or(|next| !continues_previous_line(next));

        if is_first_row {
            if let (Some(start), Some(end)) = (logical_start, logical_end(&source_lines, idx)) {
                if !add(
                    &mut result,
                    &mut skipped,
                    VirtualTextPosition::LineAbove,
                    start,
                    end,
                ) {
                    return (result, skipped);
                }
            }
        }

        if full_at.is_some_and(|n| result.len() + skipped >= n) {
            return (result, skipped);
        }
        result.push(source_line.clone());

        if is_last_row {
            // Up to where the next row's line starts: a line hidden whole
            // (compose hides a block drawn as a picture) has no row, and the
            // lines below it go below the row before it, where it would be.
            // With no line drawn after it, that is up to the buffer's end.
            let next_start = logical_start_of
                .get(idx + 1..)
                .and_then(|rest| rest.iter().find_map(|s| *s))
                .or(covered.buffer_end);
            let line_end_byte = match (line_end_byte, next_start) {
                (Some(end), Some(next)) => Some(end.max(next)),
                (end, _) => end,
            };
            if let (Some(start), Some(end)) = (logical_start, line_end_byte) {
                if !add(
                    &mut result,
                    &mut skipped,
                    VirtualTextPosition::LineBelow,
                    start,
                    end,
                ) {
                    return (result, skipped);
                }
            }
        }
    }

    (result, skipped)
}

/// One inline inlay-hint cell to splice into the token stream, with spacing
/// policy and resolved wire style.
struct InlineHintCell {
    text: String,
    style: Option<ViewTokenStyle>,
    pad_with_space: bool,
    /// See [`InlineHint::pad_to_column`].
    pad_to_column: Option<u32>,
}

/// The splice's output, carrying the column its current row has reached and the
/// hints waiting for that row to end.
///
/// The column lives on the sink because every push has to maintain it, though
/// only a `pad_to_column` hint reads it. Advances match `WrapMachine`'s, since
/// the two measure the same rows.
struct SplicedRow {
    tokens: Vec<ViewTokenWire>,
    col: usize,
    /// Hints waiting for the end of the row they were anchored in.
    row_end: Vec<(String, Option<ViewTokenStyle>, u32)>,
}

impl SplicedRow {
    /// Emit a hint at the end of the row its anchor fell in, not at the anchor.
    fn defer_to_row_end(&mut self, text: String, style: Option<ViewTokenStyle>, target: u32) {
        self.row_end.push((text, style, target));
    }

    fn flush_row_end(&mut self) {
        for (text, style, target) in std::mem::take(&mut self.row_end) {
            let end = self.col + crate::primitives::visual_layout::visual_width(&text, self.col);
            let pad = (target as usize).saturating_sub(end);
            let cell = format!("{}{text}", " ".repeat(pad));
            self.col += crate::primitives::visual_layout::visual_width(&cell, self.col);
            self.tokens.push(ViewTokenWire {
                source_offset: None,
                kind: ViewTokenWireKind::Text(cell),
                style,
            });
        }
    }

    fn push(&mut self, token: ViewTokenWire) {
        if matches!(
            token.kind,
            ViewTokenWireKind::Newline | ViewTokenWireKind::Break
        ) {
            self.flush_row_end();
        }
        match &token.kind {
            ViewTokenWireKind::Newline | ViewTokenWireKind::Break => self.col = 0,
            ViewTokenWireKind::Text(s) => {
                self.col += crate::primitives::visual_layout::visual_width(s, self.col)
            }
            ViewTokenWireKind::Space => self.col += 1,
            ViewTokenWireKind::BinaryByte(_) => self.col += 4,
            ViewTokenWireKind::Marker(m) => self.col += m.chars().count(),
        }
        self.tokens.push(token);
    }
}

/// One inline hint, resolved: everything the splice needs and no borrow of
/// editor state.
#[derive(Debug, Clone)]
pub struct InlineHint {
    /// Source byte the hint is anchored to.
    pub anchor: usize,
    pub text: String,
    pub position: VirtualTextPosition,
    /// How the underlying marker moves when text is inserted at `anchor`.
    ///
    /// The wrap index keeps its own copy of these anchors and shifts them
    /// itself (`IndexDecorations::shift_for_edit`); without the gravity it
    /// would have to assume one, and a snapshot that disagrees with the live
    /// marker makes the index lay out a line the renderer never draws.
    pub gravity: crate::view::virtual_text::MarkerGravity,
    /// Draw the hint at the END of the row its anchor falls in, left-padded to
    /// end at this column. See [`splice_inline_virtual_text`].
    pub pad_to_column: Option<u32>,
    pub pad_with_space: bool,
    /// `None` when the caller passed no theme — the scroll-math and index
    /// paths, where only the cell's *width* matters and nothing is drawn.
    pub style: Option<ViewTokenStyle>,
}

/// Resolve the inline hints anchored in `start..end`.
///
/// The state-dependent half of the splice, split out so the transform itself is
/// pure. `theme` is `Some` on the draw path (so hint colours resolve) and `None`
/// wherever the output is measured but never drawn.
///
/// `include_compose_only` is whether the pane is in page view. markdown_compose
/// emits its code-block side rails whenever any split composes the buffer, so a
/// Source-mode pane drops them the same way [`inject_virtual_lines`] drops its
/// frame lines and shows the code literally. Measuring callers pass the mode of
/// the pane they measure (`EditorState::index_decorations`), so the rows they
/// count are the rows that pane draws.
pub fn resolve_inline_hints(
    state: &EditorState,
    theme: Option<&Theme>,
    start: usize,
    end: usize,
    include_compose_only: bool,
) -> Vec<InlineHint> {
    state
        .virtual_texts
        .query_inline_in_range(start, end)
        .into_iter()
        .filter(|(_, vtext)| include_compose_only || !vtext.compose_only)
        .map(|(anchor, vtext)| InlineHint {
            anchor,
            text: vtext.text.clone(),
            position: vtext.position,
            gravity: vtext.gravity,
            pad_to_column: vtext.pad_to_column,
            pad_with_space: vtext.pad_with_space,
            style: theme.map(|t| token_style_from_ratatui(vtext.resolved_style(t))),
        })
        .collect()
}

/// Splice inline virtual text (`BeforeChar` / `AfterChar` inlay hints) into
/// the token stream as styled `source_offset: None` Text cells, **before**
/// wrapping.
///
/// This is the heart of the canonical layout model: by turning hints into
/// real cells up front, their display width participates in line wrapping,
/// in the per-character visual-column map ([`ViewLine`]), and therefore in
/// horizontal scrolling and cursor math — all from a single source of
/// truth. Previously hints were drawn only at render time, invisible to
/// wrapping and h-scroll, which dropped wrapped characters (the hint width
/// pushed real text past the row edge) and clipped the end of hinted lines
/// when scrolling.
///
/// When `VirtualText::pad_with_space` is true, padding mirrors the old
/// render-time injection exactly so normal inlay-hint output is unchanged:
///   - `BeforeChar`: `"{text} "`, or `" {text} "` when anchored on a
///     newline (an end-of-line hint).
///   - `AfterChar`:  `" {text}"`.
/// Ghost text uses `pad_with_space = false`, so its suffix stays adjacent to
/// the typed prefix.
///
/// Takes hints already resolved by [`resolve_inline_hints`] rather than
/// `&EditorState`, which is what lets the wrap index call it: the index builds
/// behind `&mut Buffer`, and a `&EditorState` alongside that does not borrow.
/// It also puts this transform on the same footing as the others in this
/// module — a pure function of tokens and decorations.
pub fn splice_inline_virtual_text(
    tokens: Vec<ViewTokenWire>,
    hints: &[InlineHint],
) -> Vec<ViewTokenWire> {
    if hints.is_empty() {
        return tokens;
    }

    // Group by anchor byte, preserving the resolver's (position, priority)
    // order. `BeforeChar` leading-space padding depends on whether the anchor
    // cell is a newline, decided while walking the token stream below.
    let mut before: HashMap<usize, Vec<InlineHintCell>> = HashMap::new();
    let mut after: HashMap<usize, Vec<InlineHintCell>> = HashMap::new();
    for hint in hints {
        match hint.position {
            VirtualTextPosition::BeforeChar => {
                before.entry(hint.anchor).or_default().push(InlineHintCell {
                    text: hint.text.clone(),
                    style: hint.style.clone(),
                    pad_with_space: hint.pad_with_space,
                    pad_to_column: hint.pad_to_column,
                });
            }
            VirtualTextPosition::AfterChar => {
                after.entry(hint.anchor).or_default().push(InlineHintCell {
                    text: hint.text.clone(),
                    style: hint.style.clone(),
                    pad_to_column: hint.pad_to_column,
                    pad_with_space: hint.pad_with_space,
                });
            }
            // Line-level positions are handled by `inject_virtual_lines`.
            _ => {}
        }
    }

    let virt = |text: String, style: Option<ViewTokenStyle>| ViewTokenWire {
        source_offset: None,
        kind: ViewTokenWireKind::Text(text),
        style,
    };

    let mut out = SplicedRow {
        tokens: Vec::with_capacity(tokens.len()),
        col: 0,
        row_end: Vec::new(),
    };
    // Whether nothing of this line's own source has been emitted yet. Only
    // used to recognise a newline that *is* the whole line — an empty line —
    // whose hints have no neighbouring text to be separated from.
    let mut at_line_start = true;
    for token in tokens {
        let src = token.source_offset;
        let is_newline = matches!(token.kind, ViewTokenWireKind::Newline);
        let line_start_cell = at_line_start;
        at_line_start = is_newline;
        match (&token.kind, src) {
            (ViewTokenWireKind::Text(s), Some(token_start)) => {
                // Split the (possibly coalesced) Text token at each hint
                // anchor so before/after cells land in the right place and
                // source-byte mapping stays exact for the surrounding text.
                let mut seg = String::new();
                let mut seg_start = token_start;
                let mut byte_idx = 0usize;
                for ch in s.chars() {
                    let anchor = token_start + byte_idx;
                    if let Some(hints) = before.get(&anchor) {
                        if !seg.is_empty() {
                            out.push(ViewTokenWire {
                                source_offset: Some(seg_start),
                                kind: ViewTokenWireKind::Text(std::mem::take(&mut seg)),
                                style: token.style.clone(),
                            });
                        }
                        seg_start = anchor;
                        for hint in hints {
                            if let Some(t) = hint.pad_to_column {
                                out.defer_to_row_end(hint.text.clone(), hint.style.clone(), t);
                                continue;
                            }
                            let text = if hint.pad_with_space {
                                format!("{} ", hint.text)
                            } else {
                                hint.text.clone()
                            };
                            out.push(virt(text, hint.style.clone()));
                        }
                    }
                    seg.push(ch);
                    byte_idx += ch.len_utf8();
                    if let Some(hints) = after.get(&anchor) {
                        out.push(ViewTokenWire {
                            source_offset: Some(seg_start),
                            kind: ViewTokenWireKind::Text(std::mem::take(&mut seg)),
                            style: token.style.clone(),
                        });
                        seg_start = token_start + byte_idx;
                        for hint in hints {
                            if let Some(t) = hint.pad_to_column {
                                out.defer_to_row_end(hint.text.clone(), hint.style.clone(), t);
                                continue;
                            }
                            let text = if hint.pad_with_space {
                                format!(" {}", hint.text)
                            } else {
                                hint.text.clone()
                            };
                            out.push(virt(text, hint.style.clone()));
                        }
                    }
                }
                if !seg.is_empty() {
                    out.push(ViewTokenWire {
                        source_offset: Some(seg_start),
                        kind: ViewTokenWireKind::Text(seg),
                        style: token.style.clone(),
                    });
                }
            }
            (kind, Some(anchor)) => {
                // Atomic source cell (Newline / Space / BinaryByte): hints
                // anchor around the whole cell. A `BeforeChar` hint on a
                // newline is an end-of-line hint and gets a leading space to
                // hold it off the text it trails.
                //
                // Unless the newline *is* the line: on an empty line there is
                // no text on either side, so the padding separates the hint
                // from nothing and merely indents it. Decorations that draw a
                // column — markdown compose's code-block side rails — then sit
                // one column inside their own frame on exactly the blank rows.
                let anchor_is_newline = matches!(kind, ViewTokenWireKind::Newline);
                let empty_line = anchor_is_newline && line_start_cell;
                if let Some(hints) = before.get(&anchor) {
                    for hint in hints {
                        if let Some(t) = hint.pad_to_column {
                            out.defer_to_row_end(hint.text.clone(), hint.style.clone(), t);
                            continue;
                        }
                        let text = if hint.pad_with_space {
                            match (anchor_is_newline, empty_line) {
                                (_, true) => hint.text.clone(),
                                (true, false) => format!(" {} ", hint.text),
                                (false, _) => format!("{} ", hint.text),
                            }
                        } else {
                            hint.text.clone()
                        };
                        out.push(virt(text, hint.style.clone()));
                    }
                }
                let after_hints = after.get(&anchor);
                out.push(token);
                if let Some(hints) = after_hints {
                    for hint in hints {
                        if let Some(t) = hint.pad_to_column {
                            out.defer_to_row_end(hint.text.clone(), hint.style.clone(), t);
                            continue;
                        }
                        let text = if hint.pad_with_space {
                            format!(" {}", hint.text)
                        } else {
                            hint.text.clone()
                        };
                        out.push(virt(text, hint.style.clone()));
                    }
                }
            }
            // Injected tokens (Break, or any `source_offset: None`) carry no
            // anchor and pass through untouched.
            _ => out.push(token),
        }
    }

    out.flush_row_end();
    out.tokens
}

#[cfg(test)]
mod conceal_tests {
    use super::*;
    use fresh_core::api::TokenColor;

    fn text_tokens(text: &str) -> Vec<ViewTokenWire> {
        vec![ViewTokenWire {
            source_offset: Some(0),
            kind: ViewTokenWireKind::Text(text.to_string()),
            style: None,
        }]
    }

    fn red(start: u32, end: u32) -> VirtualLineTextOverlay {
        VirtualLineTextOverlay {
            start,
            end,
            fg: Some(TokenColor::Named("Red".into())),
            ..Default::default()
        }
    }

    /// (text, fg) per emitted token.
    fn runs(tokens: &[ViewTokenWire]) -> Vec<(String, Option<String>)> {
        tokens
            .iter()
            .map(|t| {
                let text = match &t.kind {
                    ViewTokenWireKind::Text(s) => s.clone(),
                    _ => String::new(),
                };
                let fg = t.style.as_ref().and_then(|s| match &s.fg {
                    Some(TokenColor::Named(n)) => Some(n.clone()),
                    _ => None,
                });
                (text, fg)
            })
            .collect()
    }

    /// A plain replacement is emitted as before: its first character at the
    /// conceal's start, the rest as one unstyled injected token.
    #[test]
    fn a_plain_replacement_is_unstyled() {
        let conceals: Vec<(std::ops::Range<usize>, Option<&str>)> = vec![(0..3, Some("xyz"))];
        let out = apply_conceal_ranges(text_tokens("abc"), &conceals);
        assert_eq!(runs(&out), vec![("x".into(), None), ("yz".into(), None)]);
        assert_eq!(out[0].source_offset, Some(0));
        assert_eq!(out[1].source_offset, None);
    }

    /// The replacement's overlays style the characters they cover (byte
    /// offsets, so a multi-byte character before them is counted in bytes),
    /// one token per run, and leave the rest unstyled.
    #[test]
    fn overlays_style_their_runs_of_the_replacement() {
        // "│ " is 4 bytes: the red run "RED" is bytes 4..7.
        let overlays = [red(4, 7)];
        let conceals: Vec<crate::view::conceal::StyledConceal<'_>> =
            vec![(0..3, Some("│ RED x"), &overlays)];
        let out = apply_conceal_ranges(text_tokens("abc"), &conceals);
        assert_eq!(
            runs(&out),
            vec![
                ("│".into(), None),
                (" ".into(), None),
                ("RED".into(), Some("Red".into())),
                (" x".into(), None),
            ]
        );
        assert_eq!(out[0].source_offset, Some(0));
        assert!(out[1..].iter().all(|t| t.source_offset.is_none()));
    }

    /// An overlay on the first character styles the token that carries the
    /// conceal's source offset too.
    #[test]
    fn an_overlay_reaches_the_first_character() {
        let overlays = [red(0, 2)];
        let conceals: Vec<crate::view::conceal::StyledConceal<'_>> =
            vec![(0..3, Some("ab c"), &overlays)];
        let out = apply_conceal_ranges(text_tokens("xyz"), &conceals);
        assert_eq!(
            runs(&out),
            vec![
                ("a".into(), Some("Red".into())),
                ("b".into(), Some("Red".into())),
                (" c".into(), None),
            ]
        );
    }
}

#[cfg(test)]
mod soft_break_tests {
    use super::*;

    /// One `Text` token per source byte, the shape `build_base_tokens`
    /// produces for a plain ASCII line.
    fn chars(text: &str) -> Vec<ViewTokenWire> {
        text.char_indices()
            .map(|(i, c)| ViewTokenWire {
                source_offset: Some(i),
                kind: if c == ' ' {
                    ViewTokenWireKind::Space
                } else {
                    ViewTokenWireKind::Text(c.to_string())
                },
                style: None,
            })
            .collect()
    }

    /// The columns emitted between the injected Newline and the next source
    /// token — the continuation row's indent, as text.
    fn continuation_indent(tokens: &[ViewTokenWire]) -> String {
        let newline = tokens
            .iter()
            .position(|t| matches!(t.kind, ViewTokenWireKind::Newline))
            .expect("no soft break was injected");
        tokens[newline + 1..]
            .iter()
            .take_while(|t| t.source_offset.is_none())
            .map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => s.clone(),
                ViewTokenWireKind::Space => " ".to_string(),
                _ => String::new(),
            })
            .collect()
    }

    #[test]
    fn a_plain_break_indents_with_spaces() {
        let out = apply_soft_breaks(chars("one two"), &[SoftBreakRender::plain(3, 4)]);
        assert_eq!(continuation_indent(&out), "    ");
    }

    /// The prefix is drawn *inside* the indent, not in addition to it: the
    /// continuation row is still `indent` columns wide, which is what keeps
    /// the quoted text in the column the first row put it in.
    #[test]
    fn a_prefix_is_drawn_inside_the_indent() {
        let brk = SoftBreakRender {
            position: 3,
            indent: 4,
            prefix: Some(("▌".to_string(), None)),
        };
        let out = apply_soft_breaks(chars("one two"), &[brk]);
        assert_eq!(continuation_indent(&out), "▌   ");
    }

    /// A prefix exactly filling the indent leaves no padding behind it.
    #[test]
    fn a_prefix_filling_the_indent_emits_no_padding() {
        let brk = SoftBreakRender {
            position: 3,
            indent: 2,
            prefix: Some(("▌ ".to_string(), None)),
        };
        let out = apply_soft_breaks(chars("one two"), &[brk]);
        assert_eq!(continuation_indent(&out), "▌ ");
    }

    /// A break landing on a non-Space token keeps that token, unlike the
    /// Space case where the break consumes it.
    #[test]
    fn a_break_on_a_non_space_token_keeps_the_token() {
        let brk = SoftBreakRender {
            position: 4,
            indent: 2,
            prefix: Some(("▌ ".to_string(), None)),
        };
        let out = apply_soft_breaks(chars("one two"), &[brk]);
        assert_eq!(continuation_indent(&out), "▌ ");
        let tail: String = out
            .iter()
            .filter_map(|t| match (&t.kind, t.source_offset) {
                (ViewTokenWireKind::Text(s), Some(_)) => Some(s.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(tail, "onetwo", "no source character may be dropped");
    }
}

/// Where a hint anchored on a line break is drawn — the contract markdown
/// compose's code-block rails are anchored by.
#[cfg(test)]
mod line_break_hint_tests {
    use super::*;
    use crate::view::virtual_text::MarkerGravity;

    fn line_with_break() -> Vec<ViewTokenWire> {
        let mut tokens: Vec<ViewTokenWire> = "one"
            .char_indices()
            .map(|(i, c)| ViewTokenWire {
                source_offset: Some(i),
                kind: ViewTokenWireKind::Text(c.to_string()),
                style: None,
            })
            .collect();
        tokens.push(ViewTokenWire {
            source_offset: Some(3),
            kind: ViewTokenWireKind::Newline,
            style: None,
        });
        tokens
    }

    fn hint(anchor: usize, position: VirtualTextPosition) -> InlineHint {
        InlineHint {
            anchor,
            text: "|".to_string(),
            position,
            gravity: MarkerGravity::Right,
            pad_to_column: None,
            pad_with_space: true,
            style: None,
        }
    }

    /// Cells after the break — i.e. the head of the next row.
    fn past_the_break(tokens: &[ViewTokenWire]) -> String {
        let br = tokens
            .iter()
            .position(|t| matches!(t.kind, ViewTokenWireKind::Newline))
            .expect("the line break survives the splice");
        tokens[br + 1..]
            .iter()
            .filter_map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => Some(s.clone()),
                _ => None,
            })
            .collect()
    }

    /// So nothing that must stay on its own row can be anchored that way.
    #[test]
    fn an_after_hint_on_a_line_break_is_drawn_past_it() {
        let out = splice_inline_virtual_text(
            line_with_break(),
            &[hint(3, VirtualTextPosition::AfterChar)],
        );
        assert_eq!(past_the_break(&out), " |");
    }

    #[test]
    fn a_before_hint_on_a_line_break_is_drawn_at_the_end_of_its_line() {
        let out = splice_inline_virtual_text(
            line_with_break(),
            &[hint(3, VirtualTextPosition::BeforeChar)],
        );
        assert_eq!(past_the_break(&out), "");
        let head: String = out
            .iter()
            .take_while(|t| !matches!(t.kind, ViewTokenWireKind::Newline))
            .filter_map(|t| match &t.kind {
                ViewTokenWireKind::Text(s) => Some(s.clone()),
                _ => None,
            })
            .collect();
        // Padded on both sides — a caller sizing its own padding counts this.
        assert_eq!(head, "one | ");
    }

    /// A target column is measured against the row being spliced, so the same
    /// hint text lands on the same column whatever the content ahead of it —
    /// the property that lets an emitter working from a stale snapshot still
    /// place a column correctly.
    #[test]
    fn a_padded_hint_ends_at_its_target_column_whatever_precedes_it() {
        let col_of_glyph = |text: &str| {
            let tokens: Vec<ViewTokenWire> = text
                .char_indices()
                .map(|(i, c)| ViewTokenWire {
                    source_offset: Some(i),
                    kind: ViewTokenWireKind::Text(c.to_string()),
                    style: None,
                })
                .chain(std::iter::once(ViewTokenWire {
                    source_offset: Some(text.len()),
                    kind: ViewTokenWireKind::Newline,
                    style: None,
                }))
                .collect();
            let mut h = hint(text.len(), VirtualTextPosition::BeforeChar);
            h.pad_to_column = Some(20);
            let out = splice_inline_virtual_text(tokens, &[h]);
            let rendered: String = out
                .iter()
                .take_while(|t| !matches!(t.kind, ViewTokenWireKind::Newline))
                .filter_map(|t| match &t.kind {
                    ViewTokenWireKind::Text(s) => Some(s.clone()),
                    _ => None,
                })
                .collect();
            rendered.chars().count()
        };
        assert_eq!(col_of_glyph("one"), 20);
        assert_eq!(col_of_glyph("one two three"), 20);
        // Past the target there is nothing left to pad with, so the row simply
        // runs long rather than the glyph being dropped.
        assert_eq!(col_of_glyph(&"x".repeat(25)), 26);
    }

    #[test]
    fn unpadded_ghost_text_and_column_aligned_hints_share_a_row() {
        for (anchor, position, expected) in [
            (1, VirtualTextPosition::BeforeChar, "o_suggestionne"),
            (0, VirtualTextPosition::AfterChar, "o_suggestionne"),
            (3, VirtualTextPosition::BeforeChar, "one_suggestion"),
        ] {
            let mut ghost = hint(anchor, position);
            ghost.text = "_suggestion".to_string();
            ghost.pad_with_space = false;
            let mut rail = hint(0, VirtualTextPosition::BeforeChar);
            rail.pad_to_column = Some(20);
            let out = splice_inline_virtual_text(line_with_break(), &[rail, ghost]);
            let rendered: String = out
                .iter()
                .filter_map(|t| match &t.kind {
                    ViewTokenWireKind::Text(s) => Some(s.as_str()),
                    _ => None,
                })
                .collect();
            assert_eq!(rendered, format!("{expected:<19}|"));
            assert_eq!(past_the_break(&out), "");
        }
    }

    /// Why the break is a safe anchor: deleting the character in front of it
    /// does not move the hint to another row.
    #[test]
    fn deleting_the_last_character_does_not_move_a_break_anchored_hint() {
        let tokens: Vec<ViewTokenWire> = vec![
            ViewTokenWire {
                source_offset: Some(0),
                kind: ViewTokenWireKind::Text("o".to_string()),
                style: None,
            },
            ViewTokenWire {
                source_offset: Some(1),
                kind: ViewTokenWireKind::Text("n".to_string()),
                style: None,
            },
            ViewTokenWire {
                source_offset: Some(2),
                kind: ViewTokenWireKind::Newline,
                style: None,
            },
        ];
        let out = splice_inline_virtual_text(tokens, &[hint(2, VirtualTextPosition::BeforeChar)]);
        assert_eq!(past_the_break(&out), "");
    }
}
