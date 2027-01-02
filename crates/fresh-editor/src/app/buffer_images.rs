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
//! text pass laid out, which say which virtual line each draws.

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
    /// Its blank virtual lines, top down, at least one: where it is, and
    /// whether it is still there.
    blank: Vec<VirtualTextId>,
    /// It starts on the row of the line above them (a plugin hides its text),
    /// and steps aside while a pane's cursor is on the line, so the line can
    /// be edited there.
    over_line: bool,
    image: Arc<CapturedImage>,
    /// Drawn only in panes showing the buffer in compose view, as its blank
    /// lines are.
    compose_only: bool,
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
        let rows = image.rows.saturating_sub(u16::from(over_line)).max(1);
        let mut blank = Vec::with_capacity(usize::from(rows));
        for row in 0..rows {
            blank.push(state.virtual_texts.add_line_with_theme_keys(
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
            ));
        }
        let virtual_texts = &state.virtual_texts;
        let placed = self.buffer_images.placed.entry(buffer_id).or_default();
        // Pictures whose lines were cleared are gone.
        placed.retain(|p| virtual_texts.position_of(p.blank[0]).is_some());
        placed.push(Placed {
            blank,
            over_line,
            image,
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
        let text = crate::app::click_geometry::rows_rect(
            rect,
            view.gutter_width,
            view.compose_width,
            &view.view_mode,
        );
        let gutter = view.gutter_width.min(text.width);
        let area = ratatui::layout::Rect {
            x: text.x + gutter,
            width: text.width - gutter,
            ..text
        };
        let pane_state = self
            .buffers
            .splits()
            .and_then(|(_, views)| views.get(&pane))
            .and_then(|v| v.buffer_state(buffer_id));
        let cursor = pane_state.map(|v| v.cursors.primary().position);
        let composing = pane_state.is_some_and(|v| v.is_page_view());
        // The rows on screen: one more follows them for an empty last line
        // that has no room.
        let rows = &view.rows[..view.rows.len().min(usize::from(text.height))];
        let drawn_on: HashMap<VirtualTextId, usize> = rows
            .iter()
            .enumerate()
            .filter_map(|(i, r)| Some((r.virtual_text?, i)))
            .collect();
        let mut draws = Vec::new();
        for p in placed {
            if p.image.by_program && !programs_shown {
                continue;
            }
            let Some(anchor) = state.virtual_texts.position_of(p.blank[0]) else {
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
            if p.over_line
                && cursor.is_some_and(|c| c >= line_start && next_line.is_none_or(|n| c < n))
            {
                continue;
            }
            let on_blank = p.blank.iter().enumerate().find_map(|(k, id)| {
                let row = *drawn_on.get(id)?;
                Some(row as i32 - k as i32 - i32::from(p.over_line))
            });
            // Its line is the pane's last row, the blank ones below the pane.
            let on_line = || {
                let last = rows.last()?.first_source_byte()?;
                let ours = last >= line_start && next_line.is_none_or(|n| last < n);
                (p.over_line && (composing || !p.compose_only) && ours)
                    .then_some(rows.len() as i32 - 1)
            };
            let Some(top) = on_blank.or_else(on_line) else {
                continue;
            };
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
