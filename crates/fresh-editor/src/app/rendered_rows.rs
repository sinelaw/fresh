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
//!
//! Only a pane that frame actually drew is answered. A pane's view keeps
//! the rectangle and rows it last drew when a frame skips it (the hidden
//! sibling of a maximized split), and reading the frame under that stale
//! rectangle would hand back another pane's cells.

use fresh_core::api::{PluginResponse, RenderedCell, RenderedPane, RenderedRow};
use fresh_core::{LeafId, SplitId, WindowId};
use ratatui::buffer::Buffer;
use ratatui::layout::Rect;
use ratatui::style::Modifier;

use super::Editor;
use crate::primitives::display_width::str_width;
use crate::view::color_support::color_to_rgb;

impl Editor {
    /// Queue a request; [`Self::answer_rendered_rows_requests`] answers it
    /// once the next frame has been drawn.
    ///
    /// The window, and the split when none is named, are the ones active
    /// now: the request is about what the plugin is looking at, not whatever
    /// has focus when the frame is drawn.
    pub(super) fn handle_request_rendered_rows(
        &mut self,
        split_id: Option<SplitId>,
        request_id: u64,
    ) {
        let window = self.active_window.clone();
        let leaf = match split_id {
            Some(id) => LeafId(id),
            None => self.active_window().split_manager().active_split(),
        };
        self.pending_rendered_rows.push((window, leaf, request_id));
        self.frame_requested = true;
    }

    /// Answer every queued request from the frame that was just drawn.
    /// Called by `render` once `last_rendered_frame` holds that frame.
    pub(super) fn answer_rendered_rows_requests(&mut self) {
        if self.pending_rendered_rows.is_empty() {
            return;
        }
        for (window, leaf, request_id) in std::mem::take(&mut self.pending_rendered_rows) {
            let pane = self.rendered_pane(&window, leaf);
            self.send_plugin_response(PluginResponse::RenderedRows { request_id, pane });
        }
    }

    /// The split's content rectangle as it stands in the last drawn frame,
    /// or `None` when that frame did not draw it as a text pane.
    fn rendered_pane(&self, window_id: &WindowId, leaf: LeafId) -> Option<RenderedPane> {
        let frame = self.last_rendered_frame.as_ref()?;
        let (drawn_window, drawn) = self.drawn_text_panes.as_ref()?;
        if drawn_window != window_id || *window_id != self.active_window || !drawn.contains(&leaf) {
            return None;
        }
        let window = self.active_window();
        let buffer_id = window.split_manager().buffer_for_split(leaf)?;
        let view = window.pane_view(leaf)?;
        let rect = view.rect.intersection(frame.area);
        if rect.width == 0 || rect.height == 0 {
            return None;
        }
        // In compose mode the page is centred and the gutter is drawn in
        // the margin just left of it, not at the pane's left edge.
        let rows_at =
            crate::app::click_geometry::rows_rect(view.rect, view.gutter_width, view.compose_width);
        let gutter_start = rows_at.x.saturating_sub(rect.x).min(rect.width);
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
            gutter_start,
            gutter_width: view.gutter_width.min(rect.width - gutter_start),
            rows,
        })
    }
}

/// The cells of screen row `y` within `rect`, left to right.
///
/// The terminal backend gives the second column of a double-width
/// character a cell of its own (a blank); it is reported as `""`, so
/// joining the `ch` of a row gives back the text as drawn. Reverse video
/// is applied, so `fg` and `bg` are the colours on screen (an
/// editor-painted cursor block, a reversed selection, reverse video in a
/// terminal).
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
        let (fg, bg) = if modifier.contains(Modifier::REVERSED) {
            (cell.bg, cell.fg)
        } else {
            (cell.fg, cell.bg)
        };
        cells.push(RenderedCell {
            ch,
            fg: color_to_rgb(fg),
            bg: color_to_rgb(bg),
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
    fn row_cells_reports_reverse_video_as_shown() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 1, 1));
        buf.set_string(
            0,
            0,
            "r",
            Style::default()
                .fg(Color::Rgb(10, 20, 30))
                .bg(Color::Rgb(200, 210, 220))
                .add_modifier(Modifier::REVERSED),
        );
        let cells = row_cells(&buf, Rect::new(0, 0, 1, 1), 0);
        assert_eq!(
            cells[0].fg,
            Some((200, 210, 220)),
            "shown fg is the cell's bg"
        );
        assert_eq!(cells[0].bg, Some((10, 20, 30)), "shown bg is the cell's fg");
    }

    #[test]
    fn row_cells_reports_palette_colours_as_colours() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 2, 1));
        buf.set_string(0, 0, "i", Style::default().fg(Color::Indexed(196)));
        buf.set_string(1, 0, "n", Style::default().fg(Color::Blue));
        let cells = row_cells(&buf, Rect::new(0, 0, 2, 1), 0);
        assert_eq!(cells[0].fg, Some((255, 0, 0)), "xterm 196 is pure red");
        assert!(cells[1].fg.is_some(), "a named colour is not the default");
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
