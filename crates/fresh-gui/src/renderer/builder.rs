//! [`Builder`]: the fonts, colors and options a [`WgpuBackend`] starts with.

use std::num::NonZeroU32;

use ratatui_core::layout::Position;
use ratatui_core::style::Color;

use super::backend::{grid_size, WgpuBackend};
use super::color::ColorTable;
use super::font::{Font, FontSet};
use super::gpu::{GpuText, ATLAS_SIZE};
use super::layout::BidiMode;
use super::paint::{Painter, Palette};
use super::{Dimensions, Error, PostProcessor};

/// Builds a [`WgpuBackend`].
///
/// Defaults: 24 px rows, a 1×1 surface (size it with
/// [`with_width_and_height`](Self::with_width_and_height)), the
/// [`ColorTable::SVG`] colors, black on white for [`Color::Reset`],
/// [`BidiMode::Row`], and the system's fonts as a last fallback.
pub struct Builder<'a, P: PostProcessor> {
    user_data: P::UserData,
    primary: Font<'a>,
    fallbacks: Vec<Font<'a>>,
    font_size_px: u32,
    width: NonZeroU32,
    height: NonZeroU32,
    colors: ColorTable,
    reset_fg: Color,
    reset_bg: Color,
    bidi: BidiMode,
    system_fonts: bool,
    present_mode: Option<wgpu::PresentMode>,
}

impl<'a, P: PostProcessor> Builder<'a, P>
where
    P::UserData: Default,
{
    /// Start from `font`, the primary font.
    pub fn from_font(font: Font<'a>) -> Self {
        Self::from_font_and_user_data(font, P::UserData::default())
    }
}

impl<'a, P: PostProcessor> Builder<'a, P> {
    /// Start from `font`, the primary font, and what the post-processor is
    /// made with ([`PostProcessor::compile`]).
    pub fn from_font_and_user_data(font: Font<'a>, user_data: P::UserData) -> Self {
        Self {
            user_data,
            primary: font,
            fallbacks: Vec::new(),
            font_size_px: 24,
            width: NonZeroU32::MIN,
            height: NonZeroU32::MIN,
            colors: ColorTable::SVG,
            reset_fg: Color::Black,
            reset_bg: Color::White,
            bidi: BidiMode::default(),
            system_fonts: true,
            present_mode: None,
        }
    }

    /// Fallback fonts, tried after the primary font (for regular text) in
    /// the order given, after those added before. A bold, italic or bold
    /// italic font is tried for that style only (see [`Font`]).
    #[must_use]
    pub fn with_fonts(mut self, fonts: impl IntoIterator<Item = Font<'a>>) -> Self {
        for font in fonts {
            if !font.face().is_monospaced() {
                tracing::warn!(
                    "a fallback font is not monospaced: its glyphs may not fit the cells"
                );
            }
            self.fallbacks.push(font);
        }
        self
    }

    /// The row height in pixels; every font is scaled so its line height
    /// fills it.
    #[must_use]
    pub fn with_font_size_px(mut self, size: u32) -> Self {
        self.font_size_px = size.max(1);
        self
    }

    /// The surface's size in pixels.
    #[must_use]
    pub fn with_width_and_height(mut self, dimensions: Dimensions) -> Self {
        self.width = dimensions.width;
        self.height = dimensions.height;
        self
    }

    /// The named colors' RGB values.
    #[must_use]
    pub fn with_color_table(mut self, colors: ColorTable) -> Self {
        self.colors = colors;
        self
    }

    /// What [`Color::Reset`] is as a foreground: resolved once, with the
    /// color table the backend is built with.
    #[must_use]
    pub fn with_fg_color(mut self, fg: Color) -> Self {
        self.reset_fg = fg;
        self
    }

    /// What [`Color::Reset`] is as a background: resolved once, with the
    /// color table the backend is built with.
    #[must_use]
    pub fn with_bg_color(mut self, bg: Color) -> Self {
        self.reset_bg = bg;
        self
    }

    /// How rows with right-to-left text are drawn ([`BidiMode`]).
    #[must_use]
    pub fn with_bidi_mode(mut self, mode: BidiMode) -> Self {
        self.bidi = mode;
        self
    }

    /// Whether to fall back on the system's installed fonts for characters
    /// the given fonts lack (CJK, emoji...); on by default. They are looked
    /// for the first time a character is missing.
    #[must_use]
    pub fn with_system_fonts(mut self, enabled: bool) -> Self {
        self.system_fonts = enabled;
        self
    }

    /// The surface's present mode (default: the surface's own default,
    /// vsync).
    #[must_use]
    pub fn with_present_mode(mut self, mode: wgpu::PresentMode) -> Self {
        self.present_mode = Some(mode);
        self
    }

    /// Make the backend, drawing into a surface for `target` (a window).
    pub async fn build_with_target<'s>(
        self,
        target: impl Into<wgpu::SurfaceTarget<'s>>,
    ) -> Result<WgpuBackend<'a, 's, P>, Error> {
        let instance = wgpu::Instance::new(&wgpu::InstanceDescriptor::default());
        let surface = instance
            .create_surface(target)
            .map_err(Error::SurfaceCreationFailed)?;
        let adapter = instance
            .request_adapter(&wgpu::RequestAdapterOptions {
                compatible_surface: Some(&surface),
                ..Default::default()
            })
            .await
            .map_err(Error::AdapterRequestFailed)?;
        let limits = adapter.limits();
        let (device, queue) = adapter
            .request_device(&wgpu::DeviceDescriptor {
                required_limits: limits.clone(),
                ..Default::default()
            })
            .await
            .map_err(Error::DeviceRequestFailed)?;

        let max = limits.max_texture_dimension_2d;
        let mut surface_config = surface
            .get_default_config(
                &adapter,
                self.width.get().min(max),
                self.height.get().min(max),
            )
            .ok_or(Error::SurfaceConfigurationRequestFailed)?;
        if let Some(mode) = self.present_mode {
            surface_config.present_mode = mode;
        }
        surface.configure(&device, &surface_config);

        let mut fonts = FontSet::new(self.primary, self.fallbacks, self.font_size_px);
        if self.system_fonts {
            fonts = fonts.with_system_fonts();
        }
        let painter = Painter::new(fonts, self.bidi, ATLAS_SIZE.min(max));
        let cell = painter.cell;
        tracing::info!("cell size: {}x{} px", cell.0, cell.1);
        let grid = grid_size((surface_config.width, surface_config.height), cell);
        let gpu = GpuText::new(
            &device,
            ATLAS_SIZE.min(max),
            u32::from(grid.0) * cell.0,
            u32::from(grid.1) * cell.1,
        );
        let post = P::compile(&device, gpu.text_view(), &surface_config, self.user_data);
        let palette = Palette {
            reset_fg: self.colors.resolve(self.reset_fg, [0, 0, 0]),
            reset_bg: self.colors.resolve(self.reset_bg, [255, 255, 255]),
            table: self.colors,
        };
        Ok(WgpuBackend {
            post,
            surface,
            surface_config,
            device,
            queue,
            gpu,
            painter,
            palette,
            grid,
            cells: Vec::new(),
            dirty: vec![true; usize::from(grid.1)],
            cursor: Position::ORIGIN,
            frame: 0,
            unpresented: false,
        })
    }
}
