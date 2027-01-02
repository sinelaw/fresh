//! Post-row work: implicit trailing empty line + EOF tilde fill.
//!
//! Together these two passes own everything that runs *after* the
//! main per-row loop in `render_view_lines` finishes:
//!
//! * `render_implicit_trailing_line` — when the last actual content
//!   line ended with a newline, surface the implicit empty line that
//!   follows (so the cursor can sit there and the gutter shows the
//!   right number). Has a fallback that adds the `ViewLineMapping`
//!   entry even when there's no screen room left, so visual-line
//!   navigation can still reach the trailing line.
//! * `fill_eof_rows` — pad the bottom of the viewport with `~`
//!   markers on the split's effective editor background, unless the
//!   theme names a post-EOF shade of its own (see issues #779, #458,
//!   ratatui #1606).

use super::super::super::gutter::{one_cell, GutterPaint};
use super::super::super::style::dim_color_for_tilde;
use super::super::contexts::DecorationContext;
use super::LastLineEnd;
use crate::app::types::ViewLineMapping;
use crate::state::EditorState;
use crate::view::theme::Theme;
use crate::view::theme::ThemeStyle;
use ratatui::layout::Rect;
use ratatui::style::{Color, Style};
use ratatui::text::{Line, Span};

/// Mutable accumulators that the post-row passes append into.
pub(super) struct PostRowAccumulator<'a> {
    pub lines: &'a mut Vec<Line<'static>>,
    pub view_line_mappings: &'a mut Vec<ViewLineMapping>,
    pub lines_rendered: &'a mut usize,
    pub cursor_screen_x: &'a mut u16,
    pub cursor_screen_y: &'a mut u16,
    pub have_cursor: &'a mut bool,
}

/// Read-only inputs threaded from `render_view_lines`.
pub(super) struct PostRowContext<'a> {
    pub state: &'a EditorState,
    /// The pane's resolved left margin; see `LineRenderInput::margin`.
    pub margin: &'a crate::view::margin::MarginConfig,
    pub theme: &'a Theme,
    pub render_area: Rect,
    pub gutter_width: usize,
    pub decorations: &'a DecorationContext,
    pub cursor_line_start_byte: usize,
    pub primary_cursor_position: usize,
    /// Virtual-space columns of the primary cursor (0 when not in
    /// virtual space or the mode is off).
    pub primary_virtual_cols: usize,
    pub byte_offset_mode: bool,
    pub show_line_numbers: bool,
    pub highlight_current_line: bool,
    pub is_active: bool,
    pub visible_line_count: usize,
    pub trailing_empty_line_rendered: bool,
    /// Whether the pane hands its background to the terminal; see
    /// `LeftMarginContext::terminal_bg`.
    pub terminal_bg: bool,
}

/// Render the implicit empty line that sits after the buffer's final
/// newline (and the fallback `ViewLineMapping` for it).
///
/// No-op when the last rendered line didn't terminate with a newline,
/// when the per-row loop already produced a trailing empty line, or
/// when the buffer doesn't end with a newline at all.
pub(super) fn render_implicit_trailing_line(
    last_line_end: Option<&LastLineEnd>,
    ctx: &PostRowContext<'_>,
    acc: &mut PostRowAccumulator<'_>,
) {
    let Some(end) = last_line_end else {
        return;
    };
    if !end.terminated_with_newline {
        return;
    }
    // The last row drawn ending in a newline is not enough: a collapsed fold
    // running to the end of the buffer leaves its header as the last row, and
    // without a final newline there is no empty line after the fold to draw.
    let len = ctx.state.buffer.len();
    if len == 0 || ctx.state.buffer.slice_bytes(len - 1..len) != b"\n" {
        return;
    }

    if *acc.lines_rendered < ctx.visible_line_count && !ctx.trailing_empty_line_rendered {
        render_implicit_line_into(end, ctx, acc);
    }

    // Even when there's no screen room, ensure a `ViewLineMapping`
    // exists for the trailing line so `move_visual_line` can still
    // step into it (which triggers a viewport scroll on next render).
    ensure_trailing_mapping(ctx, acc);
}

fn render_implicit_line_into(
    _end: &LastLineEnd,
    ctx: &PostRowContext<'_>,
    acc: &mut PostRowAccumulator<'_>,
) {
    let mut implicit_line_spans = Vec::new();
    let implicit_line_byte = ctx.state.buffer.len();
    // The buffer's own number for its last line: the row above may be a
    // collapsed fold's header, with the hidden lines between them.
    let implicit_gutter_num = if ctx.byte_offset_mode {
        implicit_line_byte
    } else {
        ctx.state.buffer.get_line_number(implicit_line_byte)
    };

    let implicit_is_cursor_line = implicit_line_byte == ctx.cursor_line_start_byte;
    let implicit_cursor_bg =
        if implicit_is_cursor_line && ctx.highlight_current_line && ctx.is_active {
            Some(Style::default().theme_bg(ctx.theme, "editor.current_line_bg"))
        } else {
            None
        };

    if ctx.margin.enabled {
        push_left_margin(
            &mut implicit_line_spans,
            ctx,
            implicit_line_byte,
            implicit_gutter_num,
            implicit_is_cursor_line,
            implicit_cursor_bg.is_some(),
        );
    }

    // Fill remaining width with current_line_bg for cursor line.
    if let Some(bg) = implicit_cursor_bg {
        let gutter_w = if ctx.margin.enabled {
            ctx.margin.total_width()
        } else {
            0
        };
        let content_width = ctx.render_area.width.saturating_sub(gutter_w as u16) as usize;
        if content_width > 0 {
            implicit_line_spans.push(Span::styled(" ".repeat(content_width), bg));
        }
    }

    let implicit_y = acc.lines.len() as u16;
    acc.lines.push(Line::from(implicit_line_spans));
    *acc.lines_rendered += 1;

    // Implicit line has no content — empty mapping (gutter offset is
    // applied by `screen_to_buffer_position`).
    acc.view_line_mappings.push(ViewLineMapping {
        char_source_bytes: Vec::new(),
        visual_to_char: Vec::new(),
        line_end_byte: ctx.state.buffer.len(),
        is_plugin_virtual: false,
        virtual_text: None,
        end_exclusive: None,
        contested_end: None,
    });

    // NOTE: We intentionally do NOT update last_line_end here; the
    // implicit empty line is a visual display aid, not actual content.

    // Cursor at EOF (after the newline) lands on this implicit line — at
    // its virtual column when in virtual space.
    if ctx.primary_cursor_position == ctx.state.buffer.len() && !*acc.have_cursor {
        *acc.cursor_screen_x = ctx.gutter_width as u16 + ctx.primary_virtual_cols as u16;
        *acc.cursor_screen_y = implicit_y;
        *acc.have_cursor = true;
    }
}

fn push_left_margin(
    spans: &mut Vec<Span<'static>>,
    ctx: &PostRowContext<'_>,
    implicit_line_byte: usize,
    implicit_gutter_num: usize,
    is_cursor_line: bool,
    highlighted: bool,
) {
    let paint = GutterPaint::new(ctx.theme, ctx.show_line_numbers, ctx.terminal_bg);

    // Diagnostic indicator column.
    if ctx
        .decorations
        .diagnostic_lines
        .contains(&implicit_line_byte)
    {
        spans.push(Span::styled(
            one_cell(ctx.theme.chrome.glyphs().diagnostic_marker.clone()),
            paint.diagnostic(highlighted),
        ));
    } else {
        spans.push(Span::styled(" ", paint.ground(highlighted)));
    }

    // Line number (or byte offset in byte_offset_mode).
    let rendered_text = if ctx.state.diff_gutter.is_some() {
        // No row, so no diff numbers.
        " ".repeat(ctx.margin.width)
    } else if ctx.byte_offset_mode && ctx.show_line_numbers {
        format!("{:>width$}", implicit_gutter_num, width = ctx.margin.width)
    } else {
        let estimated_lines =
            ctx.state.buffer.line_count().unwrap_or(
                (ctx.state.buffer.len() / ctx.state.buffer.estimated_line_length()).max(1),
            );
        let margin_content = ctx.state.margins.render_line(
            implicit_gutter_num,
            crate::view::margin::MarginPosition::Left,
            estimated_lines,
            ctx.show_line_numbers,
        );
        margin_content.render(ctx.margin.width).0
    };
    let number = paint.number(is_cursor_line, ctx.byte_offset_mode);
    spans.push(Span::styled(
        rendered_text,
        paint.on_ground(number, highlighted),
    ));

    if ctx.margin.show_separator {
        let (text, style) = paint.separator(&ctx.margin.separator, highlighted);
        spans.push(Span::styled(text, style));
    }
}

fn ensure_trailing_mapping(ctx: &PostRowContext<'_>, acc: &mut PostRowAccumulator<'_>) {
    let last_mapped_byte = acc
        .view_line_mappings
        .last()
        .map(|m| m.line_end_byte)
        .unwrap_or(0);
    let near_buffer_end = last_mapped_byte + 2 >= ctx.state.buffer.len();
    let already_mapped = acc.view_line_mappings.last().is_some_and(|m| {
        m.char_source_bytes.is_empty() && m.line_end_byte == ctx.state.buffer.len()
    });
    if near_buffer_end && !already_mapped {
        acc.view_line_mappings.push(ViewLineMapping {
            char_source_bytes: Vec::new(),
            visual_to_char: Vec::new(),
            line_end_byte: ctx.state.buffer.len(),
            is_plugin_virtual: false,
            virtual_text: None,
            end_exclusive: None,
            contested_end: None,
        });
    }
}

/// The gutter of a row past the end of the buffer: the gutter's own ground,
/// and its separator when it has one, with no number.
///
/// **Only a shaded gutter runs on.** When the theme gives the gutter a
/// ground of its own (`editor.line_number_bg`, see [`GutterPaint`]) that
/// ground is the strip that says where the text begins, and stopping it at
/// the last line left a notch in it the height of the empty space below. A
/// gutter on the editor's ground has nothing to extend, and its rows keep
/// the post-EOF ground they always had.
pub(super) struct EofGutter {
    ground: Style,
    /// The indicator column and the numbers' columns, as blanks.
    blank: usize,
    separator: Option<(String, Style)>,
}

impl EofGutter {
    pub(super) fn of(ctx: &PostRowContext<'_>) -> Option<EofGutter> {
        if !ctx.margin.enabled {
            return None;
        }
        let paint = GutterPaint::new(ctx.theme, ctx.show_line_numbers, ctx.terminal_bg);
        let ground = paint.ground(false);
        ground.bg?;
        Some(EofGutter {
            ground,
            blank: 1 + ctx.margin.width,
            separator: ctx
                .margin
                .show_separator
                .then(|| paint.separator(&ctx.margin.separator, false)),
        })
    }

    fn width(&self) -> usize {
        self.blank
            + self.separator.as_ref().map_or(0, |(t, _)| {
                unicode_width::UnicodeWidthStr::width(t.as_str())
            })
    }
}

/// Pad the bottom of the viewport with `~` (when `show_tilde`) on
/// `Theme::post_eof_bg` — `effective_editor_bg` unless the theme names a
/// separate post-EOF color. Issues #779, #458 explain why we
/// don't use `Modifier::DIM` here, and ratatui #1606 explains why
/// we always emit a styled span (vs leaving the row blank).
///
/// With a `gutter` (see [`EofGutter`]) the gutter's ground runs down the
/// left of every such row, and the `~` sits in its first cell, where it
/// sits without one.
pub(super) fn fill_eof_rows(
    lines: &mut Vec<Line<'static>>,
    theme: &Theme,
    render_area: Rect,
    show_tilde: bool,
    effective_editor_bg: Color,
    gutter: Option<&EofGutter>,
) {
    let eof_fg = dim_color_for_tilde(theme.line_number_fg);
    let eof_style = Style::default()
        .fg(eof_fg)
        .bg(theme.post_eof_bg(effective_editor_bg))
        .add_modifier(theme.resolve_modifier_key("editor.after_eof_bg"));
    let width = render_area.width as usize;
    let gutter = gutter.filter(|g| g.width() <= width);
    while lines.len() < render_area.height as usize {
        let Some(g) = gutter else {
            let eof_line = if show_tilde && width > 0 {
                format!("~{}", " ".repeat(width.saturating_sub(1)))
            } else {
                " ".repeat(width)
            };
            lines.push(Line::styled(eof_line, eof_style));
            continue;
        };
        let mut spans = Vec::with_capacity(4);
        if show_tilde && g.blank > 0 {
            spans.push(Span::styled("~", g.ground.fg(eof_fg)));
            spans.push(Span::styled(" ".repeat(g.blank - 1), g.ground));
        } else {
            spans.push(Span::styled(" ".repeat(g.blank), g.ground));
        }
        if let Some((text, style)) = &g.separator {
            spans.push(Span::styled(text.clone(), *style));
        }
        spans.push(Span::styled(" ".repeat(width - g.width()), eof_style));
        lines.push(Line::from(spans));
    }
}
