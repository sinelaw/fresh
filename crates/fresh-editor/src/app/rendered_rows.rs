//! `editor.getRenderedRows()`: a split's text area exactly as it was drawn.
//!
//! Plugins that copy what is on screen (cellular-automaton's animations,
//! screenshot or "share this view" tools) used to rebuild it from the
//! buffer: re-wrapping long lines, expanding tabs, mapping highlight spans
//! to colours and redrawing the gutter in the theme's style. Each of those
//! is a copy of editor logic that drifts from the real thing (a theme that
//! hides the gutter separator, a wrapped line). This answers from the cells
//! the editor itself painted, so there is nothing to re-create.
//!
//! Requests are answered after the next frame is drawn, not from the frame
//! before them. A command run from the palette sends its request while the
//! palette is still in the last frame, painted over the pane; one frame
//! later the palette is gone.

use fresh_core::api::{PluginResponse, RenderedCell, RenderedPane, RenderedRow};
use fresh_core::{LeafId, SplitId};
use ratatui::buffer::Buffer;
use ratatui::layout::Rect;
use ratatui::style::Modifier;

use super::Editor;
use crate::primitives::display_width::str_width;
use crate::view::theme::color_to_rgb;

impl Editor {
    /// Queue a request; [`Self::answer_rendered_rows_requests`] answers it
    /// once the next frame has been drawn.
    pub(super) fn handle_request_rendered_rows(
        &mut self,
        split_id: Option<SplitId>,
        request_id: u64,
    ) {
        self.pending_rendered_rows.push((split_id, request_id));
        self.frame_requested = true;
    }

    /// Answer every queued request from the frame that was just drawn.
    /// Called by `render` once `last_rendered_frame` holds that frame.
    pub(super) fn answer_rendered_rows_requests(&mut self) {
        if self.pending_rendered_rows.is_empty() {
            return;
        }
        for (split_id, request_id) in std::mem::take(&mut self.pending_rendered_rows) {
            let pane = self.rendered_pane(split_id);
            self.send_plugin_response(PluginResponse::RenderedRows { request_id, pane });
        }
    }

    /// The split's content rectangle as it stands in the last drawn frame,
    /// or `None` when the split isn't visible in the active window.
    fn rendered_pane(&self, split_id: Option<SplitId>) -> Option<RenderedPane> {
        let frame = self.last_rendered_frame.as_ref()?;
        let window = self.active_window();
        let leaf = match split_id {
            Some(id) => LeafId(id),
            None => window.split_manager().active_split(),
        };
        let buffer_id = window.split_manager().buffer_for_split(leaf)?;
        let view = window.pane_view(leaf)?;
        // A pane laid out but not drawn this frame (hidden behind a
        // maximized split) has no rectangle on screen.
        let rect = view.rect.intersection(frame.area);
        if rect.width == 0 || rect.height == 0 {
            return None;
        }
        let rows = (0..rect.height)
            .map(|dy| {
                let source_byte = view
                    .rows
                    .get(dy as usize)
                    .and_then(|row| row.char_source_bytes.iter().flatten().next().copied());
                RenderedRow {
                    cells: row_cells(frame, rect, rect.y + dy),
                    source_byte,
                }
            })
            .collect();
        Some(RenderedPane {
            split_id: leaf.0 .0,
            buffer_id: buffer_id.0,
            width: rect.width,
            height: rect.height,
            gutter_width: view.gutter_width.min(rect.width),
            rows,
        })
    }
}

/// The cells of screen row `y` within `rect`, left to right.
///
/// The terminal backend gives the second column of a double-width
/// character a cell of its own (a blank); it is reported as `""`, so
/// joining the `ch` of a row gives back the text as drawn.
fn row_cells(frame: &Buffer, rect: Rect, y: u16) -> Vec<RenderedCell> {
    let mut cells = Vec::with_capacity(rect.width as usize);
    let mut covered = 0usize; // columns still covered by a wide character
    for x in rect.x..rect.x + rect.width {
        let cell = &frame[(x, y)];
        let ch = if covered > 0 {
            covered -= 1;
            String::new()
        } else {
            let symbol = cell.symbol();
            covered = str_width(symbol).saturating_sub(1);
            symbol.to_string()
        };
        let modifier = cell.modifier;
        cells.push(RenderedCell {
            ch,
            fg: color_to_rgb(cell.fg),
            bg: color_to_rgb(cell.bg),
            bold: modifier.contains(Modifier::BOLD),
            italic: modifier.contains(Modifier::ITALIC),
            underline: modifier.contains(Modifier::UNDERLINED),
        });
    }
    cells
}

#[cfg(test)]
mod tests {
    use super::*;
    use ratatui::style::{Color, Style};

    #[test]
    fn row_cells_reads_characters_and_styles() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 6, 1));
        buf.set_string(0, 0, "ab", Style::default().fg(Color::Rgb(1, 2, 3)));
        buf.set_string(
            2,
            0,
            "c",
            Style::default()
                .bg(Color::Rgb(4, 5, 6))
                .add_modifier(Modifier::BOLD | Modifier::ITALIC),
        );
        let cells = row_cells(&buf, Rect::new(1, 0, 3, 1), 0);
        let chars: Vec<&str> = cells.iter().map(|c| c.ch.as_str()).collect();
        assert_eq!(chars, ["b", "c", " "]);
        assert_eq!(cells[0].fg, Some((1, 2, 3)));
        assert_eq!(cells[1].bg, Some((4, 5, 6)));
        assert!(cells[1].bold && cells[1].italic && !cells[1].underline);
        assert_eq!(
            cells[2].fg, None,
            "an unpainted cell has the default colour"
        );
    }

    #[test]
    fn row_cells_reports_a_wide_character_once() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 4, 1));
        buf.set_string(0, 0, "世x", Style::default());
        let cells = row_cells(&buf, Rect::new(0, 0, 4, 1), 0);
        let chars: Vec<&str> = cells.iter().map(|c| c.ch.as_str()).collect();
        assert_eq!(chars, ["世", "", "x", " "]);
        assert_eq!(cells.len(), 4, "one entry per screen column");
    }
}
