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
//! Only a pane that frame actually drew is answered, from what its own text
//! pass recorded right after it ran ([`DrawnPane`]). A pane's view keeps the
//! rectangle and rows it last drew when a frame skips it (the hidden sibling
//! of a maximized split), and a window embed painted later in the same frame
//! settles the leaves again at the embed's rectangles; reading the frame
//! under either would hand back another pane's cells.

use fresh_core::api::{PluginResponse, RenderedCell, RenderedPane, RenderedRow};
use fresh_core::{BufferId, LeafId, SplitId, WindowId};
use ratatui::buffer::Buffer;
use ratatui::layout::Rect;
use ratatui::style::Modifier;
use std::collections::HashMap;

use super::Editor;
use crate::primitives::display_width::str_width;
use crate::services::terminal::HostColors;

/// What `getRenderedRows` needs of one pane the frame's own text pass drew.
#[derive(Debug, Clone)]
pub(crate) struct DrawnPane {
    buffer_id: BufferId,
    rect: Rect,
    gutter_width: u16,
    compose_width: Option<u16>,
    view_mode: crate::state::ViewMode,
    /// Per visual row, the first buffer byte drawn on it.
    source_bytes: Vec<Option<usize>>,
}

impl Editor {
    /// Record what the active window's text pass just drew in `leaves`.
    /// Called by `render` right after that pass, before anything else in
    /// the frame (a window embed) settles the same leaves again.
    pub(super) fn record_drawn_panes(&mut self, leaves: &[LeafId]) {
        let window = self.active_window();
        let panes: HashMap<LeafId, DrawnPane> = leaves
            .iter()
            .filter_map(|leaf| {
                let view = window.pane_view(*leaf)?;
                let (buffer_id, _) = view.drawn_from?;
                Some((
                    *leaf,
                    DrawnPane {
                        buffer_id,
                        rect: view.rect,
                        gutter_width: view.gutter_width,
                        compose_width: view.compose_width,
                        view_mode: view.view_mode.clone(),
                        source_bytes: view
                            .rows
                            .iter()
                            .map(|row| row.char_source_bytes.iter().flatten().next().copied())
                            .collect(),
                    },
                ))
            })
            .collect();
        self.drawn_text_panes = Some((self.active_window.clone(), panes));
    }

    /// Queue a request; [`Self::answer_rendered_rows_requests`] answers it
    /// once the next frame has been drawn.
    ///
    /// The window, and the split when none is named, are the ones active
    /// now: the request is about what the plugin is looking at, not whatever
    /// has focus when the frame is drawn. The active split is the effective
    /// one, so a focused buffer-group panel counts, as for `setViewMode`.
    pub(super) fn handle_request_rendered_rows(
        &mut self,
        split_id: Option<SplitId>,
        request_id: u64,
    ) {
        let window = self.active_window.clone();
        let leaf = match split_id {
            Some(id) => LeafId(id),
            None => self.active_window().effective_active_split(),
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
    /// or `None` when that frame's text pass did not draw it.
    fn rendered_pane(&self, window_id: &WindowId, leaf: LeafId) -> Option<RenderedPane> {
        let frame = self.last_rendered_frame.as_ref()?;
        let (drawn_window, drawn) = self.drawn_text_panes.as_ref()?;
        if drawn_window != window_id || *window_id != self.active_window {
            return None;
        }
        let pane = drawn.get(&leaf)?;
        let rect = pane.rect.intersection(frame.area);
        if rect.width == 0 || rect.height == 0 {
            return None;
        }
        // In compose mode the page is centred and the gutter is drawn in
        // the margin just left of it, not at the pane's left edge.
        let rows_at = crate::app::click_geometry::rows_rect(
            pane.rect,
            pane.gutter_width,
            pane.compose_width,
            &pane.view_mode,
        );
        let gutter_start = rows_at.x.saturating_sub(rect.x).min(rect.width);
        let rows = (0..rect.height)
            .map(|dy| RenderedRow {
                cells: row_cells(frame, rect, rect.y + dy, &self.host_colors),
                source_byte: pane.source_bytes.get(dy as usize).copied().flatten(),
            })
            .collect();
        Some(RenderedPane {
            split_id: leaf.0 .0,
            buffer_id: pane.buffer_id.0,
            width: rect.width,
            height: rect.height,
            gutter_start,
            gutter_width: pane.gutter_width.min(rect.width - gutter_start),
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
/// terminal), and a hidden cell reads as blank.
///
/// An ANSI color is left to the terminal the editor runs in (`host`): it is
/// reported as that says it is.
fn row_cells(frame: &Buffer, rect: Rect, y: u16, host: &HostColors) -> Vec<RenderedCell> {
    let mut cells = Vec::with_capacity(rect.width as usize);
    let mut covered = 0usize; // columns still covered by a wide character
    for x in rect.x..rect.x + rect.width {
        let cell = &frame[(x, y)];
        let modifier = cell.modifier;
        let ch = if covered > 0 {
            covered -= 1;
            String::new()
        } else {
            let symbol = cell.symbol();
            covered = str_width(symbol).saturating_sub(1);
            if modifier.contains(Modifier::HIDDEN) {
                " ".to_string()
            } else {
                symbol.to_string()
            }
        };
        let (fg, bg) = if modifier.contains(Modifier::REVERSED) {
            (cell.bg, cell.fg)
        } else {
            (cell.fg, cell.bg)
        };
        cells.push(RenderedCell {
            ch,
            fg: host.rgb(fg),
            bg: host.rgb(bg),
            bold: modifier.contains(Modifier::BOLD),
            italic: modifier.contains(Modifier::ITALIC),
            underline: modifier.contains(Modifier::UNDERLINED),
            dim: modifier.contains(Modifier::DIM),
            strikethrough: modifier.contains(Modifier::CROSSED_OUT),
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
        let cells = row_cells(&buf, Rect::new(1, 0, 3, 1), 0, &HostColors::default());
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
        let cells = row_cells(&buf, Rect::new(0, 0, 1, 1), 0, &HostColors::default());
        assert_eq!(
            cells[0].fg,
            Some((200, 210, 220)),
            "shown fg is the cell's bg"
        );
        assert_eq!(cells[0].bg, Some((10, 20, 30)), "shown bg is the cell's fg");
    }

    #[test]
    fn row_cells_reports_dim_strikethrough_and_hidden_text() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 3, 1));
        buf.set_string(0, 0, "d", Style::default().add_modifier(Modifier::DIM));
        buf.set_string(
            1,
            0,
            "s",
            Style::default().add_modifier(Modifier::CROSSED_OUT),
        );
        buf.set_string(2, 0, "h", Style::default().add_modifier(Modifier::HIDDEN));
        let cells = row_cells(&buf, Rect::new(0, 0, 3, 1), 0, &HostColors::default());
        assert!(cells[0].dim && !cells[0].strikethrough);
        assert!(cells[1].strikethrough && !cells[1].dim);
        assert_eq!(cells[2].ch, " ", "hidden text shows as blank");
    }

    #[test]
    fn row_cells_reports_palette_colours_as_colours() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 2, 1));
        buf.set_string(0, 0, "i", Style::default().fg(Color::Indexed(196)));
        buf.set_string(1, 0, "n", Style::default().fg(Color::Blue));
        let cells = row_cells(&buf, Rect::new(0, 0, 2, 1), 0, &HostColors::default());
        assert_eq!(cells[0].fg, Some((255, 0, 0)), "xterm 196 is pure red");
        assert!(cells[1].fg.is_some(), "a named colour is not the default");
    }

    #[test]
    fn row_cells_reports_a_wide_character_once() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 4, 1));
        buf.set_string(0, 0, "世x", Style::default());
        let cells = row_cells(&buf, Rect::new(0, 0, 4, 1), 0, &HostColors::default());
        let chars: Vec<&str> = cells.iter().map(|c| c.ch.as_str()).collect();
        assert_eq!(chars, ["世", "", "x", " "]);
        assert_eq!(cells.len(), 4, "one entry per screen column");
    }
}
