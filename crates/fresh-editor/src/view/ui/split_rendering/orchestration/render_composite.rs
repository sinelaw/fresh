//! Composite buffer rendering (side-by-side view of multiple source buffers).
//!
//! Reuses the view pipeline (`build_view_data`) per pane and draws each
//! aligned row with syntax highlighting, selection, and inline diff
//! highlights.
use super::super::spans::span_at;
use super::super::view_data::build_view_data;
use crate::model::composite_buffer::{AlignedRow, CompositeBuffer};
use crate::model::event::BufferId;
use crate::state::{EditorState, ViewMode};
use crate::view::composite_view::{
    pane_row, view_line_index, CompositeViewState, PaneLayout, PANE_GUTTER_WIDTH,
};
use crate::view::folding::FoldManager;
use crate::view::theme::Theme;
use crate::view::theme::ThemeStyle;
use crate::view::ui::view_pipeline::ViewLine;
use ratatui::layout::Rect;
use ratatui::style::{Color, Style};
use ratatui::text::{Line, Span};
use ratatui::widgets::Widget;
use ratatui::widgets::{Clear, Paragraph};
use std::collections::HashMap;
use std::ops::Range;
/// Render a composite buffer (side-by-side view of multiple source buffers).
/// Uses `ViewLine`s for proper syntax highlighting, ANSI handling, etc.
#[allow(clippy::too_many_arguments)]
pub(crate) fn render_composite_buffer(
    buf: &mut ratatui::buffer::Buffer,
    area: Rect,
    composite: &CompositeBuffer,
    buffers: &mut HashMap<BufferId, EditorState>,
    theme: &Theme,
    is_active: bool,
    view_state: &CompositeViewState,
    use_terminal_bg: bool,
    show_tilde: bool,
) {
    // Effective editor background: terminal default or theme-defined.
    let effective_editor_bg = if use_terminal_bg {
        Color::Reset
    } else {
        theme.editor_bg
    };
    // Clear the area first.
    Clear.render(area, buf);
    if composite.sources.is_empty() {
        return;
    }
    let layout = PaneLayout::new(composite, area.width);
    render_pane_headers(
        buf,
        area,
        composite,
        &layout,
        view_state.focused_pane,
        theme,
    );
    // Content area (below the one-row headers).
    let header_height = 1u16;
    let content_y = area.y + header_height;
    let content_height = area.height.saturating_sub(header_height);
    let visible_rows = content_height as usize;
    let scroll_row = view_state.scroll_row;
    let total_rows = composite.alignment.rows.len();
    // Build each pane's ViewLines + syntax highlighting once for the whole
    // visible range, then paint every aligned row from that prepared data.
    let pane_render_data = build_pane_render_data(
        composite,
        buffers,
        &layout,
        scroll_row,
        visible_rows,
        content_height,
        theme,
    );
    for view_row in 0..visible_rows {
        let display_row = scroll_row + view_row;
        let row_y = content_y + view_row as u16;
        if display_row >= total_rows {
            render_past_end_row(
                buf,
                area.x,
                row_y,
                &layout,
                show_tilde,
                theme,
                effective_editor_bg,
            );
            continue;
        }
        render_aligned_row(
            buf,
            area.x,
            row_y,
            display_row,
            composite,
            buffers,
            &layout,
            &pane_render_data,
            view_state,
            is_active,
            effective_editor_bg,
            theme,
        );
    }
    // Right to left the panes run from the right: the first (OLD) pane is
    // drawn on the right. Each pane's block of columns moves whole.
    if fresh_core::bidi::ui_rtl() && layout.pane_count() > 1 {
        mirror_panes(buf, area, &layout);
    }
}

/// Move every pane's columns (headers included) to where they go when the
/// panes run right to left.
fn mirror_panes(buf: &mut ratatui::buffer::Buffer, area: Rect, layout: &PaneLayout) {
    let bounds = buf.area;
    for y in area.y..area.y.saturating_add(area.height) {
        if y < bounds.y || y >= bounds.y + bounds.height {
            continue;
        }
        let row: Vec<_> = (0..area.width)
            .map(|dx| buf[(area.x + dx, y)].clone())
            .collect();
        for (dx, cell) in row.into_iter().enumerate() {
            let vx = layout.rtl_visual_x(dx as u16);
            if vx < area.width {
                buf[(area.x + vx, y)] = cell;
            }
        }
    }
    // And inside each pane its line numbers stand on the right of its text,
    // as the editor's own gutter does right to left.
    for i in 0..layout.pane_count() {
        let rows = Rect::new(
            area.x + layout.visual_pane_x(i),
            area.y + 1,
            layout.widths[i],
            area.height.saturating_sub(1),
        )
        .intersection(bounds);
        super::render_buffer::mirror_gutter(buf, rows, PANE_GUTTER_WIDTH);
    }
}
/// Render the one-row header bar for each pane (the source label), with the
/// focused pane drawn in the active-tab style.
fn render_pane_headers(
    buf: &mut ratatui::buffer::Buffer,
    area: Rect,
    composite: &CompositeBuffer,
    layout: &PaneLayout,
    focused_pane: usize,
    theme: &Theme,
) {
    let header_height = 1u16;
    let mut x_offset = area.x;
    for (idx, (source, &width)) in composite.sources.iter().zip(&layout.widths).enumerate() {
        let header_area = Rect::new(x_offset, area.y, width, header_height);
        let header_style = if idx == focused_pane {
            Style::default()
                .theme_fg(theme, "ui.tab_active_fg")
                .theme_bg(theme, "ui.tab_active_bg")
        } else {
            Style::default()
                .theme_fg(theme, "ui.tab_inactive_fg")
                .theme_bg(theme, "ui.tab_inactive_bg")
        };
        let header_text = format!(" {} ", source.label);
        let mut header = Paragraph::new(header_text).style(header_style);
        // Right to left a pane's label starts at its right.
        if fresh_core::bidi::ui_rtl() {
            header = header.alignment(ratatui::layout::Alignment::Right);
        }
        header.render(header_area, buf);
        x_offset += width + layout.separator_width;
    }
}
/// Prepared rendering data for one pane: the laid-out [`ViewLine`]s, a map
/// from source line number to its index in `lines`, and the pane's syntax
/// highlight spans.
struct PaneRenderData {
    lines: Vec<ViewLine>,
    /// The pane's file's paragraph direction (bidi).
    paragraph_direction: fresh_core::bidi::ParagraphMode,
    line_to_view_line: HashMap<usize, usize>,
    highlight_spans: Vec<crate::primitives::highlighter::HighlightSpan>,
}
/// Build the [`PaneRenderData`] for every pane over the currently visible
/// range, yielding `None` for a pane with no visible source lines (or whose
/// source buffer is gone).
fn build_pane_render_data(
    composite: &CompositeBuffer,
    buffers: &mut HashMap<BufferId, EditorState>,
    layout: &PaneLayout,
    scroll_row: usize,
    visible_rows: usize,
    content_height: u16,
    theme: &Theme,
) -> Vec<Option<PaneRenderData>> {
    let alignment = &composite.alignment;
    let mut pane_render_data: Vec<Option<PaneRenderData>> = Vec::new();
    for (pane_idx, source) in composite.sources.iter().enumerate() {
        let Some(source_state) = buffers.get_mut(&source.buffer_id) else {
            pane_render_data.push(None);
            continue;
        };
        let visible_lines: Vec<usize> = alignment
            .rows
            .iter()
            .skip(scroll_row)
            .take(visible_rows)
            .filter_map(|row| row.get_pane_line(pane_idx))
            .map(|r| r.line)
            .collect();
        let (Some(first_line), Some(last_line)) = (
            visible_lines.iter().copied().min(),
            visible_lines.iter().copied().max(),
        ) else {
            pane_render_data.push(None);
            continue;
        };
        let top_byte = source_state
            .buffer
            .line_start_offset(first_line)
            .unwrap_or(0);
        let end_byte = source_state
            .buffer
            .line_start_offset(last_line + 1)
            .unwrap_or(source_state.buffer.len());
        let highlight_spans = source_state.highlighter.highlight_viewport(
            &source_state.buffer,
            top_byte,
            end_byte,
            theme,
            1024, // highlight_context_bytes
        );
        let pane_width = layout.widths.get(pane_idx).copied().unwrap_or(80);
        let mut viewport = crate::view::viewport::Viewport::new(pane_width, content_height);
        viewport.set_top_byte(top_byte);
        viewport.line_wrap_enabled = false;
        let gutter_width = usize::from(PANE_GUTTER_WIDTH);
        let content_width = layout.text_width(pane_idx);
        let lines_needed = last_line - first_line + 10;
        let empty_folds = FoldManager::new();
        // A composite side is formatted here, not by `compute_buffer_layout`;
        // counted so the once-per-pane invariant can tell the two apart.
        super::super::instrument::count_composite_build();
        let view_data = build_view_data(
            source_state,
            &viewport,
            80,           // estimated_line_length
            lines_needed, // visible_count - enough to cover the range
            false,        // line_wrap_enabled
            content_width,
            gutter_width,
            &ViewMode::Source, // Composite view uses source mode
            &empty_folds,
            theme,
            &[], // composite panes render cursor-blind
            // Composite previews render from the top of the source buffer;
            // there is no scrolled viewport to anchor to.
            None,
        );
        let line_to_view_line = view_line_index(&view_data.lines, first_line);
        pane_render_data.push(Some(PaneRenderData {
            lines: view_data.lines,
            paragraph_direction: source_state.buffer_settings.paragraph_direction,
            line_to_view_line,
            highlight_spans,
        }));
    }
    pane_render_data
}
/// Paint the panes of a row that lies past the end of the aligned content:
/// blank cells, with a leading `~` per pane when `show_tilde` is set.
fn render_past_end_row(
    buf: &mut ratatui::buffer::Buffer,
    area_x: u16,
    row_y: u16,
    layout: &PaneLayout,
    show_tilde: bool,
    theme: &Theme,
    effective_editor_bg: Color,
) {
    let mut x = area_x;
    for &width in &layout.widths {
        let eof_area = Rect::new(x, row_y, width, 1);
        let pad_width = width as usize;
        let text = if show_tilde && pad_width > 0 {
            format!("~{}", " ".repeat(pad_width.saturating_sub(1)))
        } else {
            " ".repeat(pad_width)
        };
        let eof = Paragraph::new(text).style(
            Style::default()
                .theme_fg(theme, "editor.line_number_fg")
                .bg(theme.post_eof_bg(effective_editor_bg))
                .add_modifier(theme.resolve_modifier_key("editor.after_eof_bg")),
        );
        eof.render(eof_area, buf);
        x += width + layout.separator_width;
    }
}
/// Compute the per-pane inline-diff highlight ranges for a modification row
/// (an empty range list for every other row type, and for any pane whose
/// line content is unavailable).
fn compute_modification_inline_diffs(
    aligned_row: &AlignedRow,
    composite: &CompositeBuffer,
    buffers: &HashMap<BufferId, EditorState>,
) -> Vec<Vec<Range<usize>>> {
    let lines = |pane: usize, line: usize| -> Option<Vec<u8>> {
        buffers
            .get(&composite.sources.get(pane)?.buffer_id)?
            .buffer
            .get_line(line)
    };
    crate::app::composite_nav::row_inline_diffs(aligned_row, composite.sources.len(), &lines)
}
/// Paint one aligned content row: every pane cell plus the separators between
/// them, at `row_y`.
#[allow(clippy::too_many_arguments)]
fn render_aligned_row(
    buf: &mut ratatui::buffer::Buffer,
    area_x: u16,
    row_y: u16,
    display_row: usize,
    composite: &CompositeBuffer,
    buffers: &HashMap<BufferId, EditorState>,
    layout: &PaneLayout,
    pane_render_data: &[Option<PaneRenderData>],
    view_state: &CompositeViewState,
    is_active: bool,
    effective_editor_bg: Color,
    theme: &Theme,
) {
    use crate::model::composite_buffer::RowType;
    let aligned_row = &composite.alignment.rows[display_row];
    // Only paint the cursor row / cursor cell when this composite panel
    // actually holds keyboard focus — otherwise the OLD/NEW cursor lingers
    // visibly after Tab moves focus to the file list or comments panel.
    let is_cursor_row = display_row == view_state.cursor_row && is_active;
    let selection_cols = view_state.selection_column_range(display_row);
    // Row background based on diff type (selection is character-level).
    let row_bg = match aligned_row.row_type {
        RowType::Addition => Some("editor.diff_add_bg"),
        RowType::Deletion => Some("editor.diff_remove_bg"),
        RowType::Modification => Some("editor.diff_modify_bg"),
        RowType::HunkHeader => Some("editor.current_line_bg"),
        RowType::Context => None,
    }
    .map(|key| Style::default().theme_bg(theme, key));
    let inline_diffs = compute_modification_inline_diffs(aligned_row, composite, buffers);
    let mut x_offset = area_x;
    for (pane_idx, &width) in layout.widths.iter().enumerate() {
        let pane_area = Rect::new(x_offset, row_y, width, 1);
        render_row_pane(
            buf,
            pane_area,
            pane_idx,
            width,
            aligned_row,
            pane_render_data,
            view_state,
            &inline_diffs,
            selection_cols,
            is_cursor_row,
            row_bg,
            effective_editor_bg,
            theme,
        );
        x_offset += width;
        if layout.separator_width > 0 && pane_idx < layout.pane_count() - 1 {
            let sep_area = Rect::new(x_offset, row_y, layout.separator_width, 1);
            let sep = Paragraph::new("│").style(
                Style::default()
                    .theme_fg(theme, "ui.split_separator_fg")
                    .theme_bg(theme, "editor.bg"),
            );
            sep.render(sep_area, buf);
            x_offset += layout.separator_width;
        }
    }
}
/// Paint a single pane cell for one aligned row: either highlighted source
/// content or a blank gap/padding cell (carrying the focused-pane cursor).
#[allow(clippy::too_many_arguments)]
fn render_row_pane(
    buf: &mut ratatui::buffer::Buffer,
    pane_area: Rect,
    pane_idx: usize,
    width: u16,
    aligned_row: &AlignedRow,
    pane_render_data: &[Option<PaneRenderData>],
    view_state: &CompositeViewState,
    inline_diffs: &[Vec<Range<usize>>],
    selection_cols: Option<(usize, usize)>,
    is_cursor_row: bool,
    row_bg: Option<Style>,
    effective_editor_bg: Color,
    theme: &Theme,
) {
    use crate::model::composite_buffer::RowType;
    let left_column = view_state
        .get_pane_viewport(pane_idx)
        .map(|v| v.left_column)
        .unwrap_or(0);
    let is_focused_pane = pane_idx == view_state.focused_pane;
    let max_content_width = width.saturating_sub(PANE_GUTTER_WIDTH) as usize;
    let Some(source_line_ref) = aligned_row.get_pane_line(pane_idx) else {
        // No content for this pane (padding/gap line).
        let pane_has_selection = is_focused_pane
            && selection_cols
                .map(|(start, end)| start == 0 && end == usize::MAX)
                .unwrap_or(false);
        let bg = if pane_has_selection {
            Style::default().theme_bg(theme, "editor.selection_bg")
        } else if is_cursor_row && is_focused_pane {
            Style::default().theme_bg(theme, "editor.current_line_bg")
        } else {
            row_bg.unwrap_or_else(|| editor_ground(theme, effective_editor_bg))
        };
        if is_cursor_row && is_focused_pane && view_state.cursor_column == 0 {
            let style = Style::default()
                .theme_fg(theme, "editor.line_number_fg")
                .patch(bg);
            let cursor_style = Style::default()
                .theme_fg(theme, "editor.bg")
                .theme_bg(theme, "editor.fg");
            let padding = " ".repeat(max_content_width.saturating_sub(1));
            let line = Line::from(vec![
                Span::styled(" ".repeat(usize::from(PANE_GUTTER_WIDTH)), style),
                Span::styled(" ", cursor_style),
                Span::styled(padding, bg),
            ]);
            Paragraph::new(line).render(pane_area, buf);
        } else {
            let gap_style = bg;
            let empty_content = " ".repeat(width as usize);
            Paragraph::new(empty_content)
                .style(gap_style)
                .render(pane_area, buf);
        }
        return;
    };
    let pane_data = pane_render_data.get(pane_idx).and_then(|opt| opt.as_ref());
    let view_line_opt = pane_data.and_then(|data| {
        data.line_to_view_line
            .get(&source_line_ref.line)
            .and_then(|&idx| data.lines.get(idx))
    });
    let highlight_spans = pane_data
        .map(|data| data.highlight_spans.as_slice())
        .unwrap_or(&[]);
    // Cursor-row highlight applies only on the focused pane.
    let bg = if is_cursor_row && is_focused_pane {
        Style::default().theme_bg(theme, "editor.current_line_bg")
    } else {
        row_bg.unwrap_or_else(|| editor_ground(theme, effective_editor_bg))
    };
    let pane_selection_cols = if is_focused_pane {
        selection_cols
    } else {
        None
    };
    // The number right-aligned in the gutter, and a space before the text.
    let line_num = format!(
        "{:>digits$} ",
        source_line_ref.line + 1,
        digits = usize::from(PANE_GUTTER_WIDTH) - 1
    );
    let line_num_style = Style::default()
        .theme_fg(theme, "editor.line_number_fg")
        .patch(bg);
    let inline_ranges = inline_diffs.get(pane_idx).cloned().unwrap_or_default();
    let highlight_bg = match aligned_row.row_type {
        RowType::Deletion => Some("editor.diff_remove_highlight_bg"),
        RowType::Addition => Some("editor.diff_add_highlight_bg"),
        RowType::Modification => {
            if pane_idx == 0 {
                Some("editor.diff_remove_highlight_bg")
            } else {
                Some("editor.diff_add_highlight_bg")
            }
        }
        _ => None,
    }
    .map(|key| Style::default().theme_bg(theme, key));
    let mut spans = vec![Span::styled(line_num, line_num_style)];
    if let Some(view_line) = view_line_opt {
        render_view_line_content(
            &mut spans,
            view_line,
            highlight_spans,
            left_column,
            max_content_width,
            bg,
            theme,
            is_cursor_row && is_focused_pane,
            view_state.cursor_column,
            &inline_ranges,
            highlight_bg,
            pane_selection_cols,
        );
    } else {
        // Unreachable in practice; fall back to a padded blank row.
        tracing::warn!(
            "ViewLine missing for composite buffer: pane={}, line={}, pane_data={}",
            pane_idx,
            source_line_ref.line,
            pane_data.is_some()
        );
        let base_style = Style::default().theme_fg(theme, "editor.fg").patch(bg);
        let padding = " ".repeat(max_content_width);
        spans.push(Span::styled(padding, base_style));
    }
    // Each side of a diff shows its line in visual order, as the editor's
    // own rows do: a right-to-left line reads right to left (its padding
    // falls to the left, so it sits against the pane's right edge).
    if fresh_core::bidi::enabled() {
        if let Some(view_line) = view_line_opt {
            // Direction from the line's own characters under its file's
            // paragraph direction, as the editor's rows take it: a drawn
            // control marker (`<RLE>`) is not text.
            let mode = pane_data.map_or_else(Default::default, |d| d.paragraph_direction);
            let para_rtl = if mode.detects() {
                mode.resolve(super::render_line::bidi_row::source_first_strong(view_line))
            } else {
                mode.default_rtl()
            };
            // (A left-to-right line with no right-to-left text, nearly every
            // line, is left as it is without building a map.)
            if para_rtl || fresh_core::bidi::has_rtl(&view_line.text) {
                let cells: usize = spans[1..]
                    .iter()
                    .map(|s| crate::primitives::display_width::str_width(&s.content))
                    .sum();
                let mut map = vec![None; cells];
                super::render_line::bidi_row::reorder_row(
                    &mut spans,
                    &mut map,
                    1,
                    0,
                    para_rtl,
                    None,
                    None,
                    Style::default(),
                );
            }
        }
    }
    Paragraph::new(Line::from(spans)).render(pane_area, buf);
}
/// The pane's own ground: `effective_editor_bg` (the theme's `editor.bg`, or
/// the terminal's under `use_terminal_bg`) with `editor.bg`'s text attributes.
fn editor_ground(theme: &Theme, effective_editor_bg: Color) -> Style {
    Style::default()
        .bg(effective_editor_bg)
        .add_modifier(theme.resolve_modifier_key("editor.bg"))
}

/// Render ViewLine content with syntax highlighting to spans: the cells
/// [`pane_row`] lays out, each in its syntax colour on the row's ground
/// (a selected or changed one marked), the cursor's reversed.
#[allow(clippy::too_many_arguments)]
fn render_view_line_content(
    spans: &mut Vec<Span<'static>>,
    view_line: &ViewLine,
    highlight_spans: &[crate::primitives::highlighter::HighlightSpan],
    left_column: usize,
    max_width: usize,
    bg: Style,
    theme: &Theme,
    show_cursor: bool,
    cursor_column: usize,
    inline_ranges: &[Range<usize>],
    highlight_bg: Option<Style>,
    selection_cols: Option<(usize, usize)>,
) {
    let row = pane_row(
        view_line,
        left_column,
        max_width,
        show_cursor,
        cursor_column,
        inline_ranges,
        selection_cols,
    );
    let mut current_span_text = String::new();
    let mut current_style: Option<Style> = None;
    let mut hl_cursor = 0usize;
    // Resolved once, not per character.
    let selection = Style::default().theme_bg(theme, "editor.selection_bg");
    let plain = Style::default().theme_fg(theme, "editor.fg");
    let cursor_cell = Style::default()
        .theme_fg(theme, "editor.bg")
        .theme_bg(theme, "editor.fg");
    for cell in &row.cells {
        let highlight = cell
            .source_byte
            .and_then(|bp| span_at(highlight_spans, &mut hl_cursor, bp));
        let char_bg = if cell.selected {
            selection
        } else if cell.changed {
            highlight_bg.unwrap_or(bg)
        } else {
            bg
        };
        let char_style = if let Some(span) = highlight {
            let attrs = span
                .category
                .map(|c| theme.resolve_modifier_key(c.theme_key()))
                .unwrap_or_default();
            Style::default()
                .fg(span.color)
                .add_modifier(attrs)
                .patch(char_bg)
        } else {
            plain.patch(char_bg)
        };
        let final_style = if cell.cursor { cursor_cell } else { char_style };
        if let Some(style) = current_style {
            if style != final_style && !current_span_text.is_empty() {
                spans.push(Span::styled(std::mem::take(&mut current_span_text), style));
            }
        }
        current_style = Some(final_style);
        current_span_text.push(cell.ch);
    }
    if !current_span_text.is_empty() {
        if let Some(style) = current_style {
            spans.push(Span::styled(current_span_text, style));
        }
    }
    if row.rendered < max_width {
        let padding_len = max_width - row.rendered;
        if let Some(cursor_offset) = row.padding_cursor {
            let normal_style = bg;
            if cursor_offset > 0 {
                spans.push(Span::styled(" ".repeat(cursor_offset), normal_style));
            }
            spans.push(Span::styled(" ", cursor_cell));
            let remaining = padding_len.saturating_sub(cursor_offset + 1);
            if remaining > 0 {
                spans.push(Span::styled(" ".repeat(remaining), normal_style));
            }
        } else {
            spans.push(Span::styled(" ".repeat(padding_len), bg));
        }
    }
}
