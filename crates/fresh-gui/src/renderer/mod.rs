//! A ratatui backend that draws the cell grid with wgpu.
//!
//! Self-contained: it depends on nothing else in this crate, so it can
//! become a crate of its own. It needs wgpu, ratatui-core, rustybuzz (and
//! its ttf-parser), unicode-bidi, unicode-width, fontdb, png and tracing.
//!
//! # How a frame is drawn
//!
//! [`WgpuBackend`] keeps the cells ratatui sends it and which rows changed.
//! On [`flush`](ratatui_core::backend::Backend::flush) each changed row is
//! laid out (`layout`): cut into slots (a cell and the columns it covers),
//! put in display order ([`BidiMode`]), and shaped with rustybuzz, so
//! combining marks sit where the font puts them on their base. Each glyph is
//! rasterized once (`raster`) into a tile the size of its slot, clipped to
//! it, and kept in a glyph atlas texture (`atlas`). The row's backgrounds,
//! glyph tiles, underlines and strike-throughs are drawn into the text
//! texture, one cell per cell-sized rectangle of pixels (`gpu`), and a
//! [`PostProcessor`] puts that texture on the window's surface.
//!
//! # Cells
//!
//! The primary font is scaled so its line height (ascent + descent + line
//! gap) fills the row, with its baseline its ascent below the row's top;
//! the others are drawn at its size (pixels per em) and on its baseline. A
//! cell is as wide as the narrowest given font's advance, rounded down.
//! The cell a character is in is drawn by the first font that has it
//! ([`Builder::with_fonts`]), or, failing them, by an installed system font
//! ([`Builder::with_system_fonts`]); bold and italic without a font for them
//! are faked. Color glyphs are drawn in their colors: COLR v0 and v1, and
//! CBDT/sbix bitmaps (emoji).
//!
//! # Not supported
//!
//! SVG glyphs, blinking, a hardware cursor, ligatures across cells.

mod atlas;
mod backend;
mod builder;
mod color;
mod color_glyph;
mod font;
mod gpu;
mod layout;
mod paint;
mod raster;
mod system;

use std::fmt;
use std::num::NonZeroU32;

pub use backend::WgpuBackend;
pub use builder::Builder;
pub use color::{indexed_rgb, ColorTable, Rgb};
pub use font::Font;
pub use gpu::TEXT_FORMAT;
pub use layout::BidiMode;
pub use wgpu;

/// Puts the drawn grid (the text texture) on the surface.
pub trait PostProcessor {
    /// What [`Builder::from_font_and_user_data`] passes on to
    /// [`compile`](Self::compile).
    type UserData;

    /// Made once the device is ready. `text_view` is the text texture
    /// ([`TEXT_FORMAT`], as many whole cells as fit the surface).
    fn compile(
        device: &wgpu::Device,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
        user_data: Self::UserData,
    ) -> Self;

    /// The surface was resized; `text_view` may be a new texture.
    fn resize(
        &mut self,
        device: &wgpu::Device,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
    );

    /// Draw the frame onto `surface_view`, from the grid in `text_view`.
    /// Do not keep `surface_view`.
    fn process(
        &mut self,
        encoder: &mut wgpu::CommandEncoder,
        queue: &wgpu::Queue,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
        surface_view: &wgpu::TextureView,
    );

    /// Whether to present on the next flush even when no cell changed.
    fn needs_update(&self) -> bool {
        false
    }
}

/// A surface's size in pixels.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Dimensions {
    pub width: NonZeroU32,
    pub height: NonZeroU32,
}

/// Why a backend could not be built.
#[derive(Debug)]
pub enum Error {
    SurfaceCreationFailed(wgpu::CreateSurfaceError),
    AdapterRequestFailed(wgpu::RequestAdapterError),
    DeviceRequestFailed(wgpu::RequestDeviceError),
    /// The surface has no configuration the adapter can draw.
    SurfaceConfigurationRequestFailed,
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::SurfaceCreationFailed(e) => write!(f, "creating the surface: {e}"),
            Error::AdapterRequestFailed(e) => write!(f, "finding a GPU adapter: {e}"),
            Error::DeviceRequestFailed(e) => write!(f, "opening the GPU device: {e}"),
            Error::SurfaceConfigurationRequestFailed => {
                write!(f, "the surface has no configuration the adapter supports")
            }
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Error::SurfaceCreationFailed(e) => Some(e),
            Error::AdapterRequestFailed(e) => Some(e),
            Error::DeviceRequestFailed(e) => Some(e),
            Error::SurfaceConfigurationRequestFailed => None,
        }
    }
}
