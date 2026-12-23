//! Pictures in buffers, drawn by a program.
//!
//! A plugin runs a program that draws with the kitty graphics protocol —
//! `kitten icat`, which reads most image formats — in a terminal no pane
//! shows (`services::terminal::capture`), and gets a handle to what it drew
//! (`captureProgramImage`). It then shows the picture under a line of a
//! buffer (`placeProgramImage`): the picture gets blank virtual lines of its
//! own, as many as it is rows tall, and is painted over them after the text,
//! by the same means a terminal pane shows its program's images
//! (`terminal_images::paint_pane_images`).
//!
//! The virtual lines are what keeps the picture in place. They are anchored
//! with markers, so they move as the buffer is edited, and a plugin clears
//! them as it clears its other virtual lines; a picture whose first line is
//! gone is gone. Where the picture is on screen is read off the rows the
//! text pass laid out: the rows of its line, then its blank lines.

use crate::app::types::ViewLineMapping;
use crate::app::Editor;
use crate::model::event::BufferId;
use crate::services::terminal::capture::{CaptureRequest, CapturedImage};
use crate::view::virtual_text::{VirtualTextId, VirtualTextNamespace, VirtualTextPosition};
use std::collections::{HashMap, VecDeque};
use std::sync::Arc;

/// Pictures kept for handles; past it the least recently used go. A plugin
/// lets its handles go when it is done with them (`releaseProgramImage`), so
/// this only bounds one that doesn't. A picture already shown stays shown:
/// its placement holds it.
const MAX_CAPTURED: usize = 512;
/// How long a program may take to draw.
pub(crate) const CAPTURE_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(10);

/// A picture shown in a buffer.
struct Placed {
    /// The first of its blank virtual lines: where it is, and whether it is
    /// still there.
    first_line: VirtualTextId,
    image: Arc<CapturedImage>,
    rows: Reserved,
    /// Drawn only in panes showing the buffer in compose view, as its blank
    /// lines are.
    compose_only: bool,
}

/// The rows a picture takes: blank lines under its line, after the line's
/// own row when the picture covers it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Reserved {
    /// Blank virtual lines added under the line.
    blank: u16,
    /// The picture starts on the line's own row (a plugin hides its text),
    /// and steps aside while a pane's cursor is on the line, so the line can
    /// be edited there.
    over_line: bool,
}

/// The pictures programs drew, by handle, and those shown in buffers.
#[derive(Default)]
pub(crate) struct BufferImages {
    captured: HashMap<u64, Arc<CapturedImage>>,
    order: VecDeque<u64>,
    next: u64,
    placed: HashMap<BufferId, Vec<Placed>>,
}

impl BufferImages {
    fn keep(&mut self, image: CapturedImage) -> u64 {
        self.next += 1;
        let handle = self.next;
        self.captured.insert(handle, Arc::new(image));
        self.order.push_back(handle);
        while self.order.len() > MAX_CAPTURED {
            if let Some(old) = self.order.pop_front() {
                self.captured.remove(&old);
            }
        }
        handle
    }

    /// The picture for `handle`, which counts as using it.
    fn take_for_use(&mut self, handle: u64) -> Option<Arc<CapturedImage>> {
        let image = self.captured.get(&handle).cloned()?;
        if let Some(at) = self.order.iter().position(|&h| h == handle) {
            self.order.remove(at);
            self.order.push_back(handle);
        }
        Some(image)
    }

    /// `releaseProgramImage`: the plugin is done with `handle`.
    pub(crate) fn release(&mut self, handle: u64) {
        if self.captured.remove(&handle).is_some() {
            self.order.retain(|&h| h != handle);
        }
    }
}

/// The finished capture, back on the editor thread.
pub struct ProgramImageCaptured {
    pub callback_id: fresh_core::api::JsCallbackId,
    pub result: Result<CapturedImage, String>,
}

impl std::fmt::Debug for ProgramImageCaptured {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ProgramImageCaptured")
            .field("callback_id", &self.callback_id)
            .field("ok", &self.result.is_ok())
            .finish()
    }
}

impl Editor {
    /// `captureProgramImage`: run the program off the editor thread.
    pub(super) fn handle_capture_program_image(
        &mut self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        cols: u16,
        rows: u16,
        callback_id: fresh_core::api::JsCallbackId,
    ) {
        let reject = |editor: &Editor, why: String| {
            editor
                .plugin_manager
                .read()
                .unwrap()
                .reject_callback(callback_id, why);
        };
        if !self.config.editor.external_image_programs {
            reject(
                self,
                "images in buffers are turned off (editor.external_image_programs)".into(),
            );
            return;
        }
        let host = self.active_window().resources.graphics_host.clone();
        if !host.accepts_images() {
            reject(self, "images are turned off (terminal.graphics)".into());
            return;
        }
        let cwd = cwd.or_else(|| {
            std::env::current_dir()
                .ok()
                .map(|p| p.to_string_lossy().into_owned())
        });
        // As for `spawnHostProcess`: Workspace Trust decides.
        if let crate::services::workspace_trust::SpawnDecision::Deny(reason) = self
            .authority()
            .workspace_trust
            .decide_with(&command, &args, cwd.as_deref())
        {
            reject(self, reason);
            return;
        }
        let (Some(runtime), Some(bridge)) = (&self.tokio_runtime, &self.async_bridge) else {
            reject(self, "no runtime to run the program on".into());
            return;
        };
        let sender = bridge.sender();
        let request = CaptureRequest {
            command,
            args,
            cwd: cwd.map(std::path::PathBuf::from),
            cols,
            rows,
            cell: host.layout_cell_size(),
            timeout: CAPTURE_TIMEOUT,
        };
        runtime.spawn_blocking(move || {
            let result = crate::services::terminal::capture::capture(&request);
            #[allow(clippy::let_underscore_must_use)] // the editor is gone
            let _ = sender.send(
                crate::services::async_bridge::AsyncMessage::ProgramImageCaptured(
                    ProgramImageCaptured {
                        callback_id,
                        result,
                    },
                ),
            );
        });
    }

    /// `loadImageFile`: read the image file off the editor thread and keep it as a
    /// capture is kept. No program runs, so neither the switch for image
    /// programs nor Workspace Trust has a say; the terminal must show images.
    pub(super) fn handle_load_image_file(
        &mut self,
        path: String,
        cols: u16,
        rows: u16,
        callback_id: fresh_core::api::JsCallbackId,
    ) {
        let host = self.active_window().resources.graphics_host.clone();
        if !host.accepts_images() {
            self.plugin_manager.read().unwrap().reject_callback(
                callback_id,
                "images are turned off (terminal.graphics)".into(),
            );
            return;
        }
        let (Some(runtime), Some(bridge)) = (&self.tokio_runtime, &self.async_bridge) else {
            self.plugin_manager
                .read()
                .unwrap()
                .reject_callback(callback_id, "no runtime to read the file on".into());
            return;
        };
        let sender = bridge.sender();
        let cell = host.layout_cell_size();
        runtime.spawn_blocking(move || {
            let result = crate::services::terminal::image_file::load_image(
                std::path::Path::new(&path),
                cols,
                rows,
                cell,
            );
            #[allow(clippy::let_underscore_must_use)] // the editor is gone
            let _ = sender.send(
                crate::services::async_bridge::AsyncMessage::ProgramImageCaptured(
                    ProgramImageCaptured {
                        callback_id,
                        result,
                    },
                ),
            );
        });
    }

    /// A capture finished: keep the picture and settle the promise.
    pub(super) fn handle_program_image_captured(&mut self, done: ProgramImageCaptured) {
        let plugins = self.plugin_manager.read().unwrap();
        match done.result {
            Ok(image) => {
                let (cols, rows) = (image.cols, image.rows);
                let handle = self.buffer_images.keep(image);
                plugins.resolve_callback(
                    done.callback_id,
                    serde_json::json!({ "handle": handle, "cols": cols, "rows": rows }).to_string(),
                );
            }
            Err(why) => plugins.reject_callback(done.callback_id, why),
        }
    }

    /// `placeProgramImage`: blank virtual lines for the picture under the
    /// line holding `position`, and the picture over them (and over the
    /// line's own row, with `over_line`).
    #[allow(clippy::too_many_arguments)]
    pub(super) fn handle_place_program_image(
        &mut self,
        buffer_id: BufferId,
        handle: u64,
        position: usize,
        namespace: String,
        compose_only: bool,
        over_line: bool,
        epoch: Option<u64>,
    ) {
        let Some(image) = self.buffer_images.take_for_use(handle) else {
            tracing::debug!("placeProgramImage: no picture for handle {handle}");
            return;
        };
        let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .and_then(|w| w.buffer_state_mut(buffer_id))
        else {
            return;
        };
        let Some(position) = state.map_plugin_coord(position, epoch) else {
            return;
        };
        // At least one, which is what keeps the picture's place.
        let rows = Reserved {
            blank: image.rows.saturating_sub(u16::from(over_line)).max(1),
            over_line,
        };
        let mut first_line = None;
        for row in 0..rows.blank {
            let id = state.virtual_texts.add_line_with_theme_keys(
                position,
                String::new(),
                ratatui::style::Style::default(),
                None,
                None,
                VirtualTextPosition::LineBelow,
                VirtualTextNamespace::from_string(namespace.clone()),
                // Ahead of the line's other lines below: the picture's
                // rows come right after the line's own.
                i32::MIN + i32::from(row),
                None,
                None,
                Vec::new(),
                compose_only,
            );
            first_line.get_or_insert(id);
        }
        let Some(first_line) = first_line else {
            return;
        };
        let virtual_texts = &state.virtual_texts;
        let placed = self.buffer_images.placed.entry(buffer_id).or_default();
        // Pictures whose lines were cleared are gone.
        placed.retain(|p| virtual_texts.position_of(p.first_line).is_some());
        placed.push(Placed {
            first_line,
            image,
            rows,
            compose_only,
        });
        // And so are the buffers that are.
        let windows = &self.windows;
        self.buffer_images
            .placed
            .retain(|buffer, _| windows.values().any(|w| w.buffers.get(buffer).is_some()));
    }
}

impl Editor {
    /// Paint the picture `handle` names into `rect`, a panel's `Image`
    /// widget: from the rectangle's top-left. A picture of one placement
    /// wider than the rectangle is drawn narrower, so all of it shows (it
    /// was laid out for room the panel may not quite give it); one a
    /// program drew is cropped. A handle that names no picture leaves the
    /// rectangle as it is.
    /// Paint the picture `handle` laid out at `laid` (in the layout's
    /// cells: above the screen when scrolled past its top) into `area`, the
    /// part of it that shows (all of it, unless the panel scrolled it).
    pub(crate) fn paint_panel_image(
        &self,
        handle: u64,
        laid: fresh_ui::Rect,
        area: ratatui::layout::Rect,
        buf: &mut ratatui::buffer::Buffer,
        to_screen: bool,
    ) {
        let Some(image) = self.buffer_images.captured.get(&handle) else {
            return;
        };
        let window = self.active_window();
        if image.by_program && !window.resources.config.editor.external_image_programs {
            return;
        }
        // At the leaf's left edge, which is where the panel's text starts
        // (the leaf keeps the focus-marker gutter): a picture centred in
        // its leaf started right of the heading above it, or left of it.
        let mut draws: Vec<_> = match &image.draws[..] {
            [one] if !image.by_program => vec![one.narrowed(laid.w)],
            all => all.to_vec(),
        };
        // From the leaf's corner to the part shown: negative where the
        // panel has scrolled past its top.
        let (dx, dy) = (laid.x - i32::from(area.x), laid.y - i32::from(area.y));
        for d in &mut draws {
            d.at = (d.at.0 + dx, d.at.1 + dy);
        }
        if draws.is_empty() {
            return;
        }
        let host = &window.resources.graphics_host;
        if to_screen {
            host.record_held(draws.iter().map(|d| d.image.clone()).collect::<Vec<_>>());
        }
        let bg = window.resources.theme.read().unwrap().editor_bg;
        crate::app::terminal_images::paint_pane_images(buf, area, draws, host, to_screen, Some(bg));
    }
}

impl crate::app::window::Window {
    /// Paint the pictures shown in `buffer_id` over a pane whose text pass
    /// drew `view` into `rect`: each over its blank lines, cropped to the
    /// pane. With `to_screen` they are recorded for the outer terminal to
    /// draw (see `terminal_images`); otherwise they become half blocks.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn paint_buffer_images(
        &self,
        images: &BufferImages,
        buf: &mut ratatui::buffer::Buffer,
        pane: crate::model::event::LeafId,
        buffer_id: BufferId,
        rect: ratatui::layout::Rect,
        view: &crate::view::shell::buffer_host::PaneView,
        to_screen: bool,
    ) {
        // Turned off: programs' pictures already placed go too, not only new
        // ones. A picture read from a file ran no program, and stays.
        let programs_shown = self.resources.config.editor.external_image_programs;
        let Some(placed) = images.placed.get(&buffer_id) else {
            return;
        };
        let Some(state) = self.buffers.get(&buffer_id) else {
            return;
        };
        let text =
            crate::app::click_geometry::rows_rect(rect, view.gutter_width, view.compose_width);
        let gutter = view.gutter_width.min(text.width);
        let area = ratatui::layout::Rect {
            x: text.x + gutter,
            width: text.width - gutter,
            ..text
        };
        // This pane's cursor, which a picture over its line steps aside for,
        // and how many rows of the line at its top it has scrolled past.
        let pane_state = self
            .buffers
            .splits()
            .and_then(|(_, views)| views.get(&pane))
            .and_then(|v| v.buffer_state(buffer_id));
        let cursor = pane_state.map(|v| v.cursors.primary().position);
        let top_line = TopLine {
            byte: view.top_byte,
            rows_above: pane_state.map_or(0, |v| v.viewport.top_view_line_offset()),
        };
        // The rows on screen: one more follows them for an empty last line
        // that has no room.
        let rows = &view.rows[..view.rows.len().min(usize::from(text.height))];
        // Each picture shown: where its line is, its top row, and itself.
        let mut shown: Vec<(usize, i32, Reserved, &Placed)> = Vec::new();
        let composing = pane_state.is_some_and(|v| v.is_page_view());
        for p in placed {
            if p.image.by_program && !programs_shown {
                continue;
            }
            // A pane that doesn't draw its blank lines doesn't draw it: rows
            // can't say whether they were left out or are below the pane.
            if p.compose_only && !composing {
                continue;
            }
            let Some(anchor) = state.virtual_texts.position_of(p.first_line) else {
                continue;
            };
            // The line's bytes, where the buffer can say (a large file
            // before its line scan can't); else from the anchor on.
            let line = state.buffer.offset_to_position(anchor).map(|pos| pos.line);
            let line_start = line
                .and_then(|l| state.buffer.line_start_offset(l))
                .unwrap_or(anchor);
            let next_line = line.and_then(|l| state.buffer.line_start_offset(l + 1));
            // Not at the start of the next, where compose's conceal hides
            // the line's text again.
            if p.rows.over_line
                && cursor.is_some_and(|c| c >= line_start && next_line.is_none_or(|n| c < n))
            {
                continue;
            }
            let Some(top) = picture_top(rows, line_start, next_line, top_line, p.rows) else {
                continue;
            };
            shown.push((anchor, top, p.rows, p));
        }
        let mut draws = Vec::new();
        for (top, p) in without_overlaps(shown) {
            draws.extend(p.image.draws.iter().map(|d| {
                let mut d = d.clone();
                d.at.1 += top;
                d
            }));
        }
        if draws.is_empty() {
            return;
        }
        let host = &self.resources.graphics_host;
        if to_screen {
            host.record_held(draws.iter().map(|d| d.image.clone()).collect::<Vec<_>>());
        }
        let editor_bg = self.resources.theme.read().unwrap().editor_bg;
        crate::app::terminal_images::paint_pane_images(
            buf,
            area,
            draws,
            host,
            to_screen,
            Some(editor_bg),
        );
    }
}

/// The rows a picture takes, from its top: its line's own when it covers
/// it, and its blank lines.
fn rows_taken(rows: Reserved) -> i32 {
    i32::from(rows.blank) + i32::from(rows.over_line)
}

/// The pictures to draw, from those found a place (`(line, top, rows,
/// picture)`):
/// in the document's order, leaving out one whose rows an earlier picture
/// already takes. Two pictures never share a row, so the later one is not
/// in view: a picture whose lines are hidden whole and lie below the pane
/// finds the rows at the pane's end free of text and takes them, when they
/// are the blank lines of the picture above it (a block whose source is
/// shown pushes the next one off the pane).
fn without_overlaps<T>(mut shown: Vec<(usize, i32, Reserved, T)>) -> Vec<(i32, T)> {
    shown.sort_by_key(|(line, top, _, _)| (*line, *top));
    let mut taken: Vec<std::ops::Range<i32>> = Vec::new();
    let mut kept = Vec::new();
    for (_, top, reserved, p) in shown {
        let rows = top..top + rows_taken(reserved).max(1);
        if taken
            .iter()
            .any(|t| t.start < rows.end && rows.start < t.end)
        {
            continue;
        }
        taken.push(rows);
        kept.push((top, p));
    }
    kept
}

/// Where a pane starts: the line at its top, and how many of that line's
/// rows (its own and the virtual lines under it) are scrolled above it.
#[derive(Debug, Clone, Copy)]
struct TopLine {
    byte: usize,
    rows_above: usize,
}

/// The pane row a picture's top row is on (negative when it starts above
/// the pane), from the rows the text pass laid out: right below the last
/// row of the line starting at `line_start` (which ends before `next_line`,
/// when that is known), where its blank lines are, or on the line's first row
/// when it covers the line. `None` when they are not in view, or not drawn
/// in this pane at all (a pane outside compose view leaves out lines only
/// compose view draws).
fn picture_top(
    rows: &[ViewLineMapping],
    line_start: usize,
    next_line: Option<usize>,
    top: TopLine,
    reserved: Reserved,
) -> Option<i32> {
    // Where a row starts: its first character's byte, or for a row that
    // draws none (a blank line, or one hidden whole) its line ending's.
    let start = |r: &ViewLineMapping| r.first_source_byte().unwrap_or(r.line_end_byte);
    // A row of a line at or after the next one.
    let past_line = |r: &ViewLineMapping| next_line.is_some_and(|next| start(r) >= next);
    let in_line =
        |r: &ViewLineMapping| !r.is_plugin_virtual && start(r) >= line_start && !past_line(r);
    let blank_rows = i32::from(reserved.blank);
    match rows.iter().position(in_line) {
        Some(first) => {
            // Past the line's own rows (it may wrap) to its lines below.
            let mut i = first + 1;
            while rows.get(i).is_some_and(in_line) {
                i += 1;
            }
            let blank = rows[i..].iter().take_while(|r| r.is_plugin_virtual).count();
            // All of them, or as many as fit before the pane ends.
            let top = if reserved.over_line { first } else { i };
            (blank as i32 >= blank_rows || i + blank == rows.len()).then_some(top as i32)
        }
        None if !reserved.over_line => {
            // A line hidden whole (compose hides the lines of a block drawn
            // as a picture, the picture under the last) has no row of its
            // own: its lines below are the blank rows right before the next
            // line's first, or the pane's end.
            let end = rows
                .iter()
                .position(|r| !r.is_plugin_virtual && past_line(r))
                .unwrap_or(rows.len());
            let run = rows[..end]
                .iter()
                .rev()
                .take_while(|r| r.is_plugin_virtual)
                .count();
            let above = &rows[..end - run];
            // Nothing above it: the pane starts with the hidden lines.
            let shown_above = above
                .last()
                .map_or(top.rows_above == 0 && top.byte <= line_start, |r| {
                    start(r) < line_start
                });
            if run > 0 && shown_above && (end < rows.len() || run <= blank_rows as usize) {
                // All of them, or as many as fit before the pane ends.
                let ours = run.min(blank_rows as usize);
                return Some((end - ours) as i32);
            }
            // Scrolled past the top, the line after it drawn: right above
            // that one, whether its own lines are hidden or shown.
            let next_drawn = rows.get(end).map(start);
            if run > 0 && above.is_empty() && next_drawn.is_some() && next_drawn == next_line {
                return Some(end as i32 - blank_rows);
            }
            scrolled_into(rows, top, line_start, next_line, reserved)
        }
        None => scrolled_into(rows, top, line_start, next_line, reserved),
    }
}

/// Where a picture starts when its line is scrolled above the pane, the pane
/// starting part way into it and its lines below (see `picture_top`).
fn scrolled_into(
    rows: &[ViewLineMapping],
    top: TopLine,
    line_start: usize,
    next_line: Option<usize>,
    reserved: Reserved,
) -> Option<i32> {
    // Counted from the viewport, not from the rows: a row says only by a
    // guess whether it is a virtual line, and a blank line after them looks
    // like one. Its own rows above are taken as one (as compose's hidden line
    // is); the picture starts on it, or under it.
    if top.byte > line_start || top.rows_above == 0 {
        return None;
    }
    if top.byte == line_start {
        let start_row = i32::from(!reserved.over_line);
        return Some(start_row - top.rows_above as i32);
    }
    // The pane's top line is hidden lines before this one, which take no
    // rows: the rows are this line's when the line after it is the next drawn.
    let next_drawn = rows.iter().find(|r| !r.is_plugin_virtual);
    let ours = next_drawn.is_none_or(|r| {
        let start = r.first_source_byte().unwrap_or(r.line_end_byte);
        next_line.is_some_and(|next| start == next)
    });
    ours.then_some(-(top.rows_above as i32))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A row showing bytes `from..to` (`to` its line end), or a virtual row.
    fn row(from: usize, to: usize) -> ViewLineMapping {
        ViewLineMapping {
            char_source_bytes: (from..to).map(Some).collect(),
            visual_to_char: (0..to - from).collect(),
            line_end_byte: to,
            ..Default::default()
        }
    }
    fn blank() -> ViewLineMapping {
        ViewLineMapping {
            is_plugin_virtual: true,
            ..Default::default()
        }
    }

    fn at(byte: usize, rows_above: usize) -> TopLine {
        TopLine { byte, rows_above }
    }

    fn under(blank: u16) -> Reserved {
        Reserved {
            blank,
            over_line: false,
        }
    }

    /// A row that draws no character: a line hidden whole, ending at `end`.
    fn hidden(end: usize) -> ViewLineMapping {
        ViewLineMapping {
            line_end_byte: end,
            ..Default::default()
        }
    }

    #[test]
    fn a_picture_over_a_hidden_line_starts_on_it() {
        let over = Reserved {
            blank: 2,
            over_line: true,
        };
        let rows = [row(0, 9), hidden(19), blank(), blank(), row(20, 29)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(0, 0), over), Some(1));
    }

    /// A line hidden whole has no row: the picture under it is on the
    /// blank rows before the next line's, where the line would be.
    #[test]
    fn a_picture_under_a_line_hidden_whole_is_where_the_line_would_be() {
        let rows = [row(0, 9), blank(), blank(), blank(), row(20, 29)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(1)
        );
        // Cut by the pane's bottom.
        let rows = [row(0, 9), blank(), blank()];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(1)
        );
        // Below the pane.
        let rows = [row(0, 9)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(0, 0), under(3)), None);
    }

    /// Hidden lines that start the pane: the picture under them does too.
    #[test]
    fn a_picture_under_hidden_lines_at_the_top_starts_the_pane() {
        let rows = [blank(), blank(), blank(), row(20, 29)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(0)
        );
        // The document's last lines: nothing after them but its empty line.
        let rows = [blank(), blank(), blank(), hidden(20)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(0)
        );
    }

    #[test]
    fn a_picture_over_its_line_starts_on_it() {
        // Three rows: the line's own and two blank lines.
        let over = Reserved {
            blank: 2,
            over_line: true,
        };
        let rows = [row(0, 9), row(10, 19), blank(), blank(), row(20, 29)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(0, 0), over), Some(1));
        // Its line and one blank row above the pane: two rows above.
        let rows = [blank(), row(20, 29)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(10, 2), over), Some(-2));
    }

    #[test]
    fn a_picture_starts_under_its_line() {
        // Lines at 0, 10 (the picture's), 20; three rows of picture.
        let rows = [
            row(0, 9),
            row(10, 19),
            blank(),
            blank(),
            blank(),
            row(20, 29),
        ];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(2)
        );
        // Its line wraps onto a second row.
        let rows = [row(10, 14), row(15, 19), blank(), blank(), blank()];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(10, 0), under(3)),
            Some(2)
        );
        // Cut by the pane's bottom.
        let rows = [row(0, 9), row(10, 19), blank()];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(0, 0), under(3)),
            Some(2)
        );
    }

    #[test]
    fn a_picture_whose_line_is_above_the_pane_starts_above_it() {
        // Its line and one of its three rows above: two at the top.
        let rows = [blank(), blank(), row(20, 29)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(10, 2), under(3)),
            Some(-1)
        );
        // A blank line after it, which a row can't tell from a virtual
        // one, changes nothing.
        let rows = [blank(), blank(), blank(), row(21, 29)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(10, 2), under(3)),
            Some(-1)
        );
        // Hidden whole, with the lines before it (at 5): no rows of its own.
        let rows = [blank(), blank(), row(20, 29)];
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(5, 1), under(3)),
            Some(-1)
        );
        // Its three source lines shown and scrolled past, and a row of it.
        assert_eq!(
            picture_top(&rows, 10, Some(20), at(5, 4), under(3)),
            Some(-1)
        );
        // Another line comes next: these rows aren't its.
        assert_eq!(picture_top(&rows, 7, Some(10), at(5, 1), under(3)), None);
        // The pane starting at another line, nor are these.
        let rows = [blank(), blank(), blank(), row(21, 29)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(20, 1), under(3)), None);
    }

    /// The bug this guards: with the Typst block's source shown, its picture
    /// takes the pane's last rows, and the LaTeX block under it, its lines
    /// hidden whole and below the pane, found those rows free of text and
    /// was drawn over them.
    #[test]
    fn a_picture_on_rows_an_earlier_one_takes_is_left_out() {
        let shown = vec![(300, 17, under(2), "latex"), (200, 17, under(2), "typst")];
        assert_eq!(without_overlaps(shown), vec![(17, "typst")]);
    }

    #[test]
    fn pictures_on_rows_of_their_own_are_all_drawn() {
        let over = Reserved {
            blank: 1,
            over_line: true,
        };
        let shown = vec![
            (300, 9, under(3), "c"),
            (100, 2, over, "a"),
            (200, 4, under(2), "b"),
        ];
        assert_eq!(without_overlaps(shown), vec![(2, "a"), (4, "b"), (9, "c")]);
    }

    #[test]
    fn a_picture_over_its_line_takes_the_line_row_too() {
        let over = Reserved {
            blank: 2,
            over_line: true,
        };
        // Rows 5, 6 and 7: a picture starting on 7 shares the last.
        let shown = vec![(100, 5, over, "a"), (200, 7, under(1), "b")];
        assert_eq!(without_overlaps(shown), vec![(5, "a")]);
    }

    #[test]
    fn a_pane_without_its_lines_shows_no_picture() {
        // Outside compose view the blank lines aren't drawn: the next line
        // follows right away.
        let rows = [row(0, 9), row(10, 19), row(20, 29), row(30, 39)];
        assert_eq!(picture_top(&rows, 10, Some(20), at(0, 0), under(3)), None);
    }
}
