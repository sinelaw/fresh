//! [`WgpuBackend`]: the ratatui [`Backend`] that keeps the cells, paints the
//! rows that changed into the text texture, and has the post-processor put
//! the texture on the window.

use ratatui_core::backend::{Backend, ClearType, WindowSize};
use ratatui_core::buffer::Cell;
use ratatui_core::layout::{Position, Size};

use super::color::{ColorTable, Rgb};
use super::gpu::GpuText;
use super::layout::BidiMode;
use super::paint::{Painter, Palette};
use super::PostProcessor;

/// A ratatui backend drawing into a wgpu surface. Made by a
/// [`Builder`](super::Builder).
///
/// `'f` is the font data's lifetime, `'s` the surface's (the window's).
///
/// The grid is as many whole cells as fit the surface, from its top-left.
/// Each [`flush`](Backend::flush) paints the rows whose cells changed into
/// the text texture and, when something was painted (or the post-processor
/// asks for it), has the post-processor present the frame. There is no
/// hardware cursor: its position is kept for ratatui, not drawn.
pub struct WgpuBackend<'f, 's, P: PostProcessor> {
    pub(super) post: P,
    pub(super) surface: wgpu::Surface<'s>,
    pub(super) surface_config: wgpu::SurfaceConfiguration,
    pub(super) device: wgpu::Device,
    pub(super) queue: wgpu::Queue,
    pub(super) gpu: GpuText,
    pub(super) painter: Painter<'f>,
    pub(super) palette: Palette,
    /// Columns and rows.
    pub(super) grid: (u16, u16),
    pub(super) cells: Vec<Cell>,
    pub(super) dirty: Vec<bool>,
    pub(super) cursor: Position,
    pub(super) frame: u64,
    /// A frame was painted that could not be presented: present the next
    /// flush even if nothing changes.
    pub(super) unpresented: bool,
}

/// How many whole cells fit `pixels`.
pub(super) fn grid_size(pixels: (u32, u32), cell: (u32, u32)) -> (u16, u16) {
    let fit = |px: u32, cell: u32| (px / cell.max(1)).min(u32::from(u16::MAX)) as u16;
    (fit(pixels.0, cell.0), fit(pixels.1, cell.1))
}

impl<'f, 's, P: PostProcessor> WgpuBackend<'f, 's, P> {
    /// The post-processor.
    pub fn post_processor(&self) -> &P {
        &self.post
    }

    /// The post-processor, to change.
    pub fn post_processor_mut(&mut self) -> &mut P {
        &mut self.post
    }

    /// A cell's size in pixels.
    pub fn cell_size(&self) -> (u32, u32) {
        self.painter.cell
    }

    /// The bidi mode rows are drawn in.
    pub fn bidi_mode(&self) -> BidiMode {
        self.painter.bidi
    }

    /// Draw rows in `mode` from now on (every row is painted again).
    pub fn set_bidi_mode(&mut self, mode: BidiMode) {
        if self.painter.bidi != mode {
            self.painter.bidi = mode;
            self.dirty.fill(true);
        }
    }

    /// Use `table` for the named colors from now on (every row is painted
    /// again). The reset colors stay as they were resolved when the backend
    /// was built.
    pub fn update_color_table(&mut self, table: ColorTable) {
        self.palette.table = table;
        self.dirty.fill(true);
    }

    /// Call now and then (every frame is fine): whether the system's fonts,
    /// searched for in the background, have just arrived after a character
    /// was drawn without them. Every row is then painted again at the next
    /// flush; the caller should draw.
    pub fn poll_fonts(&mut self) -> bool {
        let arrived = self.painter.fonts.system_fonts_arrived();
        if arrived {
            self.dirty.fill(true);
        }
        arrived
    }

    /// The reset foreground and background, as drawn.
    pub fn reset_colors(&self) -> (Rgb, Rgb) {
        (self.palette.reset_fg, self.palette.reset_bg)
    }

    /// Fit the surface to a window now `width` × `height` pixels (clamped to
    /// the device's largest texture). Every row is painted again; a change
    /// in the grid's size empties it, as ratatui expects.
    pub fn resize(&mut self, width: u32, height: u32) {
        let max = self.device.limits().max_texture_dimension_2d;
        let (width, height) = (width.min(max), height.min(max));
        if width == 0
            || height == 0
            || (width == self.surface_config.width && height == self.surface_config.height)
        {
            return;
        }
        self.surface_config.width = width;
        self.surface_config.height = height;
        self.surface.configure(&self.device, &self.surface_config);

        let cell = self.painter.cell;
        let grid = grid_size((width, height), cell);
        if grid != self.grid {
            tracing::debug!(
                "grid resized from {}x{} to {}x{}",
                self.grid.0,
                self.grid.1,
                grid.0,
                grid.1
            );
            self.grid = grid;
            self.gpu.resize(
                &self.device,
                &self.queue,
                u32::from(grid.0) * cell.0,
                u32::from(grid.1) * cell.1,
            );
            self.cells.clear();
        }
        self.dirty = vec![true; usize::from(self.grid.1)];
        self.post
            .resize(&self.device, self.gpu.text_view(), &self.surface_config);
    }

    /// Make sure there is a cell for every place in the grid.
    fn fill_grid(&mut self) {
        let len = usize::from(self.grid.0) * usize::from(self.grid.1);
        if self.cells.len() != len {
            self.cells.resize(len, Cell::EMPTY);
            self.dirty = vec![true; usize::from(self.grid.1)];
        }
        if self.dirty.len() != usize::from(self.grid.1) {
            self.dirty = vec![true; usize::from(self.grid.1)];
        }
    }

    fn mark_rows(&mut self, cells: std::ops::Range<usize>) {
        let cols = usize::from(self.grid.0).max(1);
        if cells.is_empty() {
            return;
        }
        for row in cells.start / cols..=(cells.end - 1) / cols {
            if let Some(d) = self.dirty.get_mut(row) {
                *d = true;
            }
        }
    }

    /// Paint the dirty rows, and present.
    fn paint_and_present(&mut self) {
        let any_dirty = self.dirty.iter().any(|&d| d);
        if !any_dirty && !self.unpresented && !self.post.needs_update() {
            return;
        }
        self.frame += 1;
        let cols = usize::from(self.grid.0);
        self.painter.begin();
        let mut dropped_rows = Vec::new();
        for (y, dirty) in self.dirty.iter_mut().enumerate() {
            if !std::mem::take(dirty) || cols == 0 {
                continue;
            }
            let row = &self.cells[y * cols..(y + 1) * cols];
            let dropped = self.painter.dropped;
            self.painter
                .paint_row(row, y as u32, &self.palette, self.frame);
            if self.painter.dropped > dropped {
                dropped_rows.push(y);
            }
        }
        // Painted again next flush, when this frame's glyphs may go.
        for y in dropped_rows {
            self.dirty[y] = true;
        }
        if self.painter.dropped > 0 {
            tracing::warn!(
                "{} glyphs left out: the glyph atlas is full",
                self.painter.dropped
            );
        }
        for (rect, coverage) in &self.painter.uploads {
            self.gpu.upload(&self.queue, *rect, coverage);
        }

        let mut encoder = self
            .device
            .create_command_encoder(&wgpu::CommandEncoderDescriptor {
                label: Some("Grid Encoder"),
            });
        self.gpu.draw(
            &self.device,
            &self.queue,
            &mut encoder,
            &self.painter.instances,
        );

        let Some(surface_texture) = self.acquire() else {
            // The grid is painted; it is presented with the next flush.
            self.queue.submit(Some(encoder.finish()));
            self.unpresented = true;
            return;
        };
        let surface_view = surface_texture
            .texture
            .create_view(&wgpu::TextureViewDescriptor::default());
        self.post.process(
            &mut encoder,
            &self.queue,
            self.gpu.text_view(),
            &self.surface_config,
            &surface_view,
        );
        self.queue.submit(Some(encoder.finish()));
        surface_texture.present();
        self.unpresented = false;
    }

    /// The surface's next texture; reconfigured once if it is outdated or
    /// lost.
    fn acquire(&mut self) -> Option<wgpu::SurfaceTexture> {
        match self.surface.get_current_texture() {
            Ok(texture) => Some(texture),
            Err(wgpu::SurfaceError::Outdated | wgpu::SurfaceError::Lost) => {
                self.surface.configure(&self.device, &self.surface_config);
                self.surface
                    .get_current_texture()
                    .inspect_err(|e| tracing::error!("surface texture: {e}"))
                    .ok()
            }
            Err(e) => {
                tracing::error!("surface texture: {e}");
                None
            }
        }
    }
}

impl<P: PostProcessor> Backend for WgpuBackend<'_, '_, P> {
    type Error = std::io::Error;

    fn draw<'a, I>(&mut self, content: I) -> std::io::Result<()>
    where
        I: Iterator<Item = (u16, u16, &'a Cell)>,
    {
        use unicode_width::UnicodeWidthStr;

        self.fill_grid();
        let (cols, rows) = (usize::from(self.grid.0), usize::from(self.grid.1));
        for (x, y, cell) in content {
            let (x, y) = (usize::from(x), usize::from(y));
            if x >= cols || y >= rows {
                continue;
            }
            let index = y * cols + x;
            self.cells[index] = cell.clone();
            // A wide character covers the cells after it.
            let width = cell.symbol().width().max(1);
            let end = (index + width).min((y + 1) * cols);
            for covered in &mut self.cells[index + 1..end] {
                *covered = Cell::new("");
            }
            self.dirty[y] = true;
        }
        Ok(())
    }

    fn hide_cursor(&mut self) -> std::io::Result<()> {
        Ok(())
    }

    fn show_cursor(&mut self) -> std::io::Result<()> {
        Ok(())
    }

    fn get_cursor_position(&mut self) -> std::io::Result<Position> {
        Ok(self.cursor)
    }

    fn set_cursor_position<Pos: Into<Position>>(&mut self, position: Pos) -> std::io::Result<()> {
        let p: Position = position.into();
        self.cursor = Position::new(
            p.x.min(self.grid.0.saturating_sub(1)),
            p.y.min(self.grid.1.saturating_sub(1)),
        );
        Ok(())
    }

    fn clear(&mut self) -> std::io::Result<()> {
        self.fill_grid();
        self.cells.fill(Cell::EMPTY);
        self.dirty.fill(true);
        self.cursor = Position::ORIGIN;
        Ok(())
    }

    fn clear_region(&mut self, clear_type: ClearType) -> std::io::Result<()> {
        self.fill_grid();
        let cols = usize::from(self.grid.0);
        let line_start = usize::from(self.cursor.y) * cols;
        let at = (line_start + usize::from(self.cursor.x)).min(self.cells.len());
        let range = match clear_type {
            ClearType::All => return self.clear(),
            ClearType::AfterCursor => at..self.cells.len(),
            ClearType::BeforeCursor => 0..at,
            ClearType::CurrentLine => line_start..(line_start + cols).min(self.cells.len()),
            ClearType::UntilNewLine => at..(line_start + cols).min(self.cells.len()),
        };
        self.cells[range.clone()].fill(Cell::EMPTY);
        self.mark_rows(range);
        Ok(())
    }

    fn size(&self) -> std::io::Result<Size> {
        Ok(Size::new(self.grid.0, self.grid.1))
    }

    fn window_size(&mut self) -> std::io::Result<WindowSize> {
        Ok(WindowSize {
            columns_rows: Size::new(self.grid.0, self.grid.1),
            pixels: Size::new(
                self.surface_config.width.min(u32::from(u16::MAX)) as u16,
                self.surface_config.height.min(u32::from(u16::MAX)) as u16,
            ),
        })
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.fill_grid();
        self.paint_and_present();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::grid_size;

    #[test]
    fn grid_is_whole_cells() {
        assert_eq!(grid_size((1280, 800), (11, 24)), (116, 33));
        assert_eq!(grid_size((10, 23), (11, 24)), (0, 0));
        assert_eq!(grid_size((u32::MAX, 24), (1, 24)), (u16::MAX, 1));
    }
}
