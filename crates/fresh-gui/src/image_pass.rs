//! Pictures over the cells: a post-processing pass for the wgpu backend.
//!
//! `ratatui-wgpu` draws the cell grid into a texture, then hands it to a
//! [`PostProcessor`] to put on the window's surface. [`ImagePass`] copies the
//! grid onto the surface pixel for pixel, and then draws the frame's images
//! ([`GuiImage`]) over it as textured quads, in grid coordinates.
//!
//! The grid is a whole number of cells, so it is up to a cell smaller than
//! the surface. The default post-processor stretches it over the surface,
//! sampling the nearest texel: at a scale just off 1:1 a pixel row here and
//! there is drawn twice or not at all, which cuts the bottoms off some
//! lines' letters. Here it is drawn at 1:1 from the top-left, and the
//! margin right and below is the application's background color
//! ([`FrameImages::set_background`]).
//!
//! Each image (each rectangle of one a placement shows) is uploaded once and
//! kept while it lives, within a budget; a piece of it is a quad with its own
//! source rectangle, so scrolling and scaling cost nothing but the draw. (A
//! program that changes the rectangle a placement shows has it uploaded
//! anew.) Images shown smaller than their pixels get a mip chain.
//!
//! An image under text (kitty's negative z) goes over each cell's background
//! and under everything else drawn in the cell: a pixel of the grid that is
//! not its cell's background (a glyph) stays on top.
//!
//! The application sets the frame's images on the shared [`FrameImages`]
//! while it renders; the backend's flush that follows runs this pass. Last
//! of all it draws the title bar's logo ([`ImagePass::set_logo`]).

use std::collections::HashMap;
use std::mem::size_of;
use std::sync::{Arc, Mutex, MutexGuard, Weak};

use ratatui::style::Color;
use ratatui_wgpu::wgpu;
use ratatui_wgpu::{ColorTable, PostProcessor};

use crate::logo::{LogoLayer, LogoPlacement};

/// Decoded pixels: RGBA, 4 bytes each, straight alpha.
pub type Pixels = Arc<dyn AsRef<[u8]> + Send + Sync>;

/// GPU memory kept for images no frame shows, past which the least recently
/// shown go.
const CACHE_BUDGET_BYTES: usize = 192 << 20;

/// A piece of an image for a frame to draw over its cells.
#[derive(Clone)]
pub struct GuiImage {
    /// Identifies the image (not the piece): its upload is kept by this and
    /// [`Self::region`].
    pub key: u64,
    /// The whole image, `width` × `height` RGBA, straight alpha.
    pub width: u32,
    pub height: u32,
    pub pixels: Pixels,
    /// The rectangle of the image its placement shows (x, y, width,
    /// height): nothing outside it shows, not even through filtering.
    pub region: [u32; 4],
    /// Where the piece goes: left, top, right, bottom, in grid cells
    /// (fractional).
    pub dest: [f32; 4],
    /// What of the image it shows: left, top, right, bottom, in its pixels.
    pub src: [f32; 4],
    /// Shown smaller than its pixels (it needs a mip chain).
    pub minified: bool,
    /// Under text: its cells and their backgrounds.
    pub under_text: Option<UnderText>,
}

/// The cells under a piece drawn under text, with each one's background:
/// the image covers a cell's background and nothing else drawn there.
#[derive(Debug, Clone, PartialEq)]
pub struct UnderText {
    /// The first cell, and how many across.
    pub col: u16,
    pub row: u16,
    pub cols: u16,
    /// Row by row.
    pub backgrounds: Vec<Color>,
}

impl std::fmt::Debug for GuiImage {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GuiImage")
            .field("key", &self.key)
            .field("size", &(self.width, self.height))
            .field("region", &self.region)
            .field("dest", &self.dest)
            .field("src", &self.src)
            .field("minified", &self.minified)
            .field("under_text", &self.under_text)
            .finish()
    }
}

impl GuiImage {
    fn same_draw(&self, other: &GuiImage) -> bool {
        self.key == other.key
            && self.region == other.region
            && self.dest == other.dest
            && self.src == other.src
            && self.minified == other.minified
            && self.under_text == other.under_text
    }

    fn texture_key(&self) -> TextureKey {
        (self.key, self.region)
    }
}

/// Colors as the grid is drawn with them: what a cell's `Color` comes out as.
#[derive(Debug, Clone, Default)]
pub struct Palette {
    pub table: ColorTable,
    /// What `Color::Reset` backgrounds come out as.
    pub reset_bg: [u8; 3],
}

impl Palette {
    /// The RGB a cell of this color is drawn in — as `ratatui-wgpu` resolves
    /// it.
    pub fn rgb(&self, color: Color) -> [u8; 3] {
        let t = &self.table;
        match color {
            Color::Reset => self.reset_bg,
            Color::Black => t.BLACK,
            Color::Red => t.RED,
            Color::Green => t.GREEN,
            Color::Yellow => t.YELLOW,
            Color::Blue => t.BLUE,
            Color::Magenta => t.MAGENTA,
            Color::Cyan => t.CYAN,
            Color::Gray => t.GRAY,
            Color::DarkGray => t.DARKGRAY,
            Color::LightRed => t.LIGHTRED,
            Color::LightGreen => t.LIGHTGREEN,
            Color::LightYellow => t.LIGHTYELLOW,
            Color::LightBlue => t.LIGHTBLUE,
            Color::LightMagenta => t.LIGHTMAGENTA,
            Color::LightCyan => t.LIGHTCYAN,
            Color::White => t.WHITE,
            Color::Rgb(r, g, b) => [r, g, b],
            Color::Indexed(i) => xterm_256(i),
        }
    }
}

/// The xterm 256-color palette, which `ratatui-wgpu` draws indexed colors
/// in (the first 16 included, whatever its color table says).
fn xterm_256(i: u8) -> [u8; 3] {
    const BASE: [[u8; 3]; 16] = [
        [0x00, 0x00, 0x00],
        [0x80, 0x00, 0x00],
        [0x00, 0x80, 0x00],
        [0x80, 0x80, 0x00],
        [0x00, 0x00, 0x80],
        [0x80, 0x00, 0x80],
        [0x00, 0x80, 0x80],
        [0xc0, 0xc0, 0xc0],
        [0x80, 0x80, 0x80],
        [0xff, 0x00, 0x00],
        [0x00, 0xff, 0x00],
        [0xff, 0xff, 0x00],
        [0x00, 0x00, 0xff],
        [0xff, 0x00, 0xff],
        [0x00, 0xff, 0xff],
        [0xff, 0xff, 0xff],
    ];
    const LEVELS: [u8; 6] = [0x00, 0x5f, 0x87, 0xaf, 0xd7, 0xff];
    match i {
        0..=15 => BASE[usize::from(i)],
        16..=231 => {
            let i = usize::from(i - 16);
            [LEVELS[i / 36], LEVELS[(i / 6) % 6], LEVELS[i % 6]]
        }
        _ => {
            let v = 8 + 10 * (i - 232);
            [v, v, v]
        }
    }
}

/// The images the next flush draws, set by the application while it renders,
/// in the order they are drawn (lowest first).
#[derive(Debug, Default)]
pub struct FrameImages {
    /// The grid the frame was rendered for, (columns, rows).
    pub grid: (u16, u16),
    pub images: Vec<GuiImage>,
    /// How cell colors come out, for images under text.
    pub palette: Palette,
    /// The grid's size in pixels as the backend composites it (its columns
    /// and rows times the exact cell size), set by the pass.
    pub grid_px: (u32, u32),
    /// The color of the window's margin, right of and below the grid (the
    /// editor's background); `None` for the backend's reset background.
    background: Option<Color>,
    /// Set on every change; the pass clears it once it has drawn them.
    changed: bool,
}

impl FrameImages {
    /// Replace the frame's images (a no-op when nothing changed).
    pub fn set(&mut self, grid: (u16, u16), images: Vec<GuiImage>) {
        let same = self.grid == grid
            && self.images.len() == images.len()
            && self.images.iter().zip(&images).all(|(a, b)| a.same_draw(b));
        if !same {
            self.grid = grid;
            self.images = images;
            self.changed = true;
        }
    }

    /// The margin's color (see [`Self::background`]); a change redraws.
    pub fn set_background(&mut self, color: Option<Color>) {
        if self.background != color {
            self.background = color;
            self.changed = true;
        }
    }

    /// How cell colors come out, for images under text.
    pub fn set_palette(&mut self, palette: Palette) {
        self.palette = palette;
        self.changed = true;
    }

    /// The backend's color table changed (a theme switch); the reset
    /// background stays as the backend resolved it.
    pub fn set_color_table(&mut self, table: ColorTable) {
        self.palette.table = table;
        self.changed = true;
    }

    /// The exact cell size in pixels, once the backend has a grid.
    pub fn cell_px(&self, cols: u16, rows: u16) -> Option<(u16, u16)> {
        let (w, h) = self.grid_px;
        if cols == 0 || rows == 0 || w == 0 || h == 0 {
            return None;
        }
        let cw = u16::try_from(w / u32::from(cols)).ok()?;
        let ch = u16::try_from(h / u32::from(rows)).ok()?;
        (cw > 0 && ch > 0).then_some((cw, ch))
    }
}

pub type SharedFrameImages = Arc<Mutex<FrameImages>>;

/// The frame's images, even if a panic poisoned the lock: they are plain
/// data, whole between calls.
pub fn lock(shared: &SharedFrameImages) -> MutexGuard<'_, FrameImages> {
    shared.lock().unwrap_or_else(|e| e.into_inner())
}

/// An image (a rectangle of it) by its key and the rectangle.
type TextureKey = (u64, [u32; 4]);

/// An uploaded image.
struct Uploaded {
    bind_group: wgpu::BindGroup,
    /// Its pixels: once nothing holds them the image is gone, and so is
    /// this.
    source: Weak<dyn AsRef<[u8]> + Send + Sync>,
    /// GPU memory it takes.
    bytes: usize,
    /// Whether it has a mip chain.
    mipped: bool,
    /// The frame that last drew it.
    last_used: u64,
}

/// The grid blit, then the images over it.
pub struct ImagePass {
    blit_pipeline: wgpu::RenderPipeline,
    blit_layout: wgpu::BindGroupLayout,
    /// The grid texture, for the blit; made again when it changes.
    blit_bindings: Option<wgpu::BindGroup>,
    shared: SharedFrameImages,
    device: wgpu::Device,
    pipeline: wgpu::RenderPipeline,
    image_layout: wgpu::BindGroupLayout,
    grid_layout: wgpu::BindGroupLayout,
    /// The composited grid and the cell backgrounds, for images under text;
    /// made again when either texture changes.
    grid_bindings: Option<wgpu::BindGroup>,
    /// One texel per cell: its background where an image goes under text
    /// (alpha 1), elsewhere clear.
    cell_backgrounds: wgpu::Texture,
    sampler: wgpu::Sampler,
    instances: wgpu::Buffer,
    instance_capacity: usize,
    textures: HashMap<TextureKey, Uploaded>,
    frame: u64,
    /// The title bar's logo, over everything (see [`crate::logo`]).
    logo: LogoLayer,
}

/// Per piece: where it goes in clip space, its source rectangle in texture
/// coordinates, where it is on the grid (0..1), and whether it goes under
/// text.
const INSTANCE_FLOATS: usize = 16;
const INSTANCE_SIZE: usize = INSTANCE_FLOATS * size_of::<f32>();

/// Textures are uploaded premultiplied, in the same encoding the grid is
/// composited in (sRGB values in a linear format); the fragment shader
/// converts like the grid's blit does, so an image's colors match the
/// cells'.
const SHADER: &str = r#"
const USE_SRGB: bool = __USE_SRGB__;

struct Instance {
    @location(0) rect: vec4<f32>,
    @location(1) uv: vec4<f32>,
    @location(2) grid: vec4<f32>,
    @location(3) flags: vec4<f32>,
}

struct Out {
    @builtin(position) pos: vec4<f32>,
    @location(0) uv: vec2<f32>,
    @location(1) grid_uv: vec2<f32>,
    @location(2) flags: vec4<f32>,
}

@vertex
fn vs_main(@builtin(vertex_index) i: u32, inst: Instance) -> Out {
    // A triangle strip over the rectangle: (0,0) (1,0) (0,1) (1,1).
    let t = vec2<f32>(f32(i & 1u), f32((i >> 1u) & 1u));
    var out: Out;
    out.pos = vec4<f32>(mix(inst.rect.x, inst.rect.z, t.x), mix(inst.rect.y, inst.rect.w, t.y), 0.0, 1.0);
    out.uv = vec2<f32>(mix(inst.uv.x, inst.uv.z, t.x), mix(inst.uv.y, inst.uv.w, t.y));
    out.grid_uv = vec2<f32>(mix(inst.grid.x, inst.grid.z, t.x), mix(inst.grid.y, inst.grid.w, t.y));
    out.flags = inst.flags;
    return out;
}

@group(0) @binding(0) var image: texture_2d<f32>;
@group(0) @binding(1) var image_sampler: sampler;
@group(1) @binding(0) var grid: texture_2d<f32>;
@group(1) @binding(1) var cell_bg: texture_2d<f32>;

fn texel_at(uv: vec2<f32>, size: vec2<f32>) -> vec2<i32> {
    return vec2<i32>(clamp(floor(uv * size), vec2<f32>(0.0), size - 1.0));
}

@fragment
fn fs_main(in: Out) -> @location(0) vec4<f32> {
    // Sampled first, in uniform control flow (it takes derivatives).
    let c = textureSample(image, image_sampler, in.uv);
    if in.flags.x > 0.5 {
        // Under text: over the cell's background, under anything else.
        let bg = textureLoad(cell_bg, texel_at(in.grid_uv, vec2<f32>(textureDimensions(cell_bg))), 0);
        if bg.a < 0.5 {
            discard;
        }
        let px = textureLoad(grid, texel_at(in.grid_uv, vec2<f32>(textureDimensions(grid))), 0).rgb;
        if any(abs(px - bg.rgb) > vec3<f32>(1.5 / 255.0)) {
            discard;
        }
    }
    if c.a <= 0.0 {
        discard;
    }
    var rgb = c.rgb / c.a;
    if USE_SRGB {
        rgb = pow(rgb, vec3<f32>(2.2));
    }
    return vec4<f32>(rgb * c.a, c.a);
}
"#;

/// The grid onto the surface at 1:1 (the pass's viewport is the grid);
/// converted for an sRGB surface as the default blit does.
const BLIT_SHADER: &str = r#"
const USE_SRGB: bool = __USE_SRGB__;

@group(0) @binding(0) var grid: texture_2d<f32>;

@vertex
fn vs_main(@builtin(vertex_index) i: u32) -> @builtin(position) vec4<f32> {
    // One triangle over the whole surface.
    let v = vec2<f32>(f32((i << 1u) & 2u), f32(i & 2u));
    return vec4<f32>(v * vec2<f32>(2.0, -2.0) + vec2<f32>(-1.0, 1.0), 0.0, 1.0);
}

@fragment
fn fs_main(@builtin(position) pos: vec4<f32>) -> @location(0) vec4<f32> {
    let size = vec2<i32>(textureDimensions(grid));
    let p = clamp(vec2<i32>(floor(pos.xy)), vec2<i32>(0), size - vec2<i32>(1));
    // (Clamped only for safety: the viewport keeps it in the grid.)
    let c = textureLoad(grid, p, 0);
    if USE_SRGB {
        return vec4<f32>(pow(c.rgb, vec3<f32>(2.2)), c.a);
    }
    return c;
}
"#;

fn plain_texture_entry(binding: u32, filterable: bool) -> wgpu::BindGroupLayoutEntry {
    wgpu::BindGroupLayoutEntry {
        binding,
        visibility: wgpu::ShaderStages::FRAGMENT,
        ty: wgpu::BindingType::Texture {
            sample_type: wgpu::TextureSampleType::Float { filterable },
            view_dimension: wgpu::TextureViewDimension::D2,
            multisampled: false,
        },
        count: None,
    }
}

impl PostProcessor for ImagePass {
    type UserData = SharedFrameImages;

    fn compile(
        device: &wgpu::Device,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
        shared: Self::UserData,
    ) -> Self {
        record_grid_px(&shared, text_view);
        let srgb = if surface_config.format.is_srgb() {
            "true"
        } else {
            "false"
        };

        let blit_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("Grid Blit Layout"),
            entries: &[plain_texture_entry(0, false)],
        });
        let blit_shader = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("Grid Blit Shader"),
            source: wgpu::ShaderSource::Wgsl(BLIT_SHADER.replace("__USE_SRGB__", srgb).into()),
        });
        let blit_pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("Grid Blit Pipeline Layout"),
            bind_group_layouts: &[&blit_layout],
            immediate_size: 0,
        });
        let blit_pipeline = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("Grid Blit Pipeline"),
            layout: Some(&blit_pipeline_layout),
            vertex: wgpu::VertexState {
                module: &blit_shader,
                entry_point: Some("vs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                buffers: &[],
            },
            primitive: wgpu::PrimitiveState::default(),
            depth_stencil: None,
            multisample: wgpu::MultisampleState::default(),
            fragment: Some(wgpu::FragmentState {
                module: &blit_shader,
                entry_point: Some("fs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                targets: &[Some(wgpu::ColorTargetState {
                    format: surface_config.format,
                    blend: None,
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            multiview_mask: None,
            cache: None,
        });

        let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            label: Some("Image Sampler"),
            address_mode_u: wgpu::AddressMode::ClampToEdge,
            address_mode_v: wgpu::AddressMode::ClampToEdge,
            address_mode_w: wgpu::AddressMode::ClampToEdge,
            mag_filter: wgpu::FilterMode::Linear,
            min_filter: wgpu::FilterMode::Linear,
            mipmap_filter: wgpu::MipmapFilterMode::Linear,
            ..Default::default()
        });

        let image_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("Image Bindings Layout"),
            entries: &[
                plain_texture_entry(0, true),
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                    count: None,
                },
            ],
        });
        let grid_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("Image Grid Layout"),
            entries: &[plain_texture_entry(0, false), plain_texture_entry(1, false)],
        });

        let source = SHADER.replace("__USE_SRGB__", srgb);
        let shader = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("Image Shader"),
            source: wgpu::ShaderSource::Wgsl(source.into()),
        });

        let pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("Image Pipeline Layout"),
            bind_group_layouts: &[&image_layout, &grid_layout],
            immediate_size: 0,
        });

        let attribute = |i: u32| wgpu::VertexAttribute {
            format: wgpu::VertexFormat::Float32x4,
            offset: u64::from(i) * 4 * size_of::<f32>() as u64,
            shader_location: i,
        };
        let attributes = [attribute(0), attribute(1), attribute(2), attribute(3)];
        let pipeline = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("Image Pipeline"),
            layout: Some(&pipeline_layout),
            vertex: wgpu::VertexState {
                module: &shader,
                entry_point: Some("vs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                buffers: &[wgpu::VertexBufferLayout {
                    array_stride: INSTANCE_SIZE as u64,
                    step_mode: wgpu::VertexStepMode::Instance,
                    attributes: &attributes,
                }],
            },
            primitive: wgpu::PrimitiveState {
                topology: wgpu::PrimitiveTopology::TriangleStrip,
                ..Default::default()
            },
            depth_stencil: None,
            multisample: wgpu::MultisampleState::default(),
            fragment: Some(wgpu::FragmentState {
                module: &shader,
                entry_point: Some("fs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                targets: &[Some(wgpu::ColorTargetState {
                    format: surface_config.format,
                    blend: Some(wgpu::BlendState::PREMULTIPLIED_ALPHA_BLENDING),
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            multiview_mask: None,
            cache: None,
        });

        let instance_capacity = 16;
        let instances = create_instance_buffer(device, instance_capacity);
        let cell_backgrounds = create_cell_backgrounds(device, (1, 1));

        Self {
            blit_pipeline,
            blit_layout,
            blit_bindings: None,
            shared,
            device: device.clone(),
            pipeline,
            image_layout,
            grid_layout,
            grid_bindings: None,
            cell_backgrounds,
            sampler,
            instances,
            instance_capacity,
            textures: HashMap::new(),
            frame: 0,
            logo: LogoLayer::new(device, surface_config),
        }
    }

    fn resize(
        &mut self,
        device: &wgpu::Device,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
    ) {
        let _ = device;
        self.logo.resize(surface_config);
        record_grid_px(&self.shared, text_view);
        // The grid texture is a new one.
        self.grid_bindings = None;
        self.blit_bindings = None;
    }

    fn process(
        &mut self,
        encoder: &mut wgpu::CommandEncoder,
        queue: &wgpu::Queue,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
        surface_view: &wgpu::TextureView,
    ) {
        self.grid_and_images(encoder, queue, text_view, surface_config, surface_view);
        self.logo.draw(encoder, queue, surface_config, surface_view);
    }

    fn needs_update(&self) -> bool {
        lock(&self.shared).changed || self.logo.needs_update()
    }
}

impl ImagePass {
    /// Show the title bar's logo at `placement`, or hide it; see
    /// [`LogoLayer::set_logo`].
    pub fn set_logo(&mut self, placement: Option<LogoPlacement>) -> bool {
        self.logo.set_logo(placement)
    }

    /// The grid blit, then the frame's images over it.
    fn grid_and_images(
        &mut self,
        encoder: &mut wgpu::CommandEncoder,
        queue: &wgpu::Queue,
        text_view: &wgpu::TextureView,
        surface_config: &wgpu::SurfaceConfiguration,
        surface_view: &wgpu::TextureView,
    ) {
        let (margin, grid, images, palette) = {
            let mut shared = lock(&self.shared);
            shared.changed = false;
            let palette = shared.palette.clone();
            let [r, g, b] = shared
                .background
                .map_or(palette.reset_bg, |c| palette.rgb(c));
            // As the blit converts the grid's colors.
            let channel = |v: u8| {
                let v = f64::from(v) / 255.0;
                if surface_config.format.is_srgb() {
                    v.powf(2.2)
                } else {
                    v
                }
            };
            let margin = wgpu::Color {
                r: channel(r),
                g: channel(g),
                b: channel(b),
                a: 1.0,
            };
            (margin, shared.grid, shared.images.clone(), palette)
        };
        self.blit(encoder, text_view, surface_view, margin);
        self.frame += 1;

        let (cols, rows) = (f32::from(grid.0.max(1)), f32::from(grid.1.max(1)));
        let max_dim = self.device.limits().max_texture_dimension_2d;
        let mut instances: Vec<f32> = Vec::with_capacity(images.len() * INSTANCE_FLOATS);
        let mut keys = Vec::with_capacity(images.len());
        let mut any_under_text = false;
        for image in &images {
            let Some(region) = clamp_region(image) else {
                continue;
            };
            let key = image.texture_key();
            let stale = self
                .textures
                .get(&key)
                .is_none_or(|u| image.minified && !u.mipped);
            if stale {
                let uploaded = self.upload(queue, image, region, max_dim);
                self.textures.insert(key, uploaded);
            }
            if let Some(uploaded) = self.textures.get_mut(&key) {
                uploaded.last_used = self.frame;
            }
            let [x0, y0, x1, y1] = image.dest;
            // Grid cells to the grid's 0..1, and to clip space: the viewport
            // is the grid (1:1, top left), x right and y down.
            let grid_uv = [x0 / cols, y0 / rows, x1 / cols, y1 / rows];
            let clip = [
                grid_uv[0] * 2.0 - 1.0,
                1.0 - grid_uv[1] * 2.0,
                grid_uv[2] * 2.0 - 1.0,
                1.0 - grid_uv[3] * 2.0,
            ];
            // Image pixels to the uploaded rectangle's 0..1.
            let [rx, ry, rw, rh] = region.map(|v| v as f32);
            let [sx0, sy0, sx1, sy1] = image.src;
            let uv = [
                (sx0 - rx) / rw,
                (sy0 - ry) / rh,
                (sx1 - rx) / rw,
                (sy1 - ry) / rh,
            ];
            let under = image.under_text.is_some();
            any_under_text |= under;
            instances.extend_from_slice(&clip);
            instances.extend_from_slice(&uv);
            instances.extend_from_slice(&grid_uv);
            instances.extend_from_slice(&[if under { 1.0 } else { 0.0 }, 0.0, 0.0, 0.0]);
            keys.push(key);
        }
        self.evict();

        if keys.is_empty() {
            return;
        }
        if any_under_text {
            self.write_cell_backgrounds(queue, grid, &images, &palette);
        }
        if self.grid_bindings.is_none() {
            self.grid_bindings = Some(self.grid_bind_group(text_view));
        }
        if keys.len() > self.instance_capacity {
            self.instance_capacity = keys.len().next_power_of_two();
            self.instances = create_instance_buffer(&self.device, self.instance_capacity);
        }
        let bytes: Vec<u8> = instances.iter().flat_map(|f| f.to_ne_bytes()).collect();
        queue.write_buffer(&self.instances, 0, &bytes);

        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("Image Pass"),
            color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                view: surface_view,
                resolve_target: None,
                ops: wgpu::Operations {
                    load: wgpu::LoadOp::Load,
                    store: wgpu::StoreOp::Store,
                },
                depth_slice: None,
            })],
            ..Default::default()
        });
        // The quads are placed in the grid's coordinates.
        grid_viewport(&mut pass, text_view);
        pass.set_pipeline(&self.pipeline);
        pass.set_vertex_buffer(0, self.instances.slice(..));
        if let Some(bindings) = &self.grid_bindings {
            pass.set_bind_group(1, bindings, &[]);
        }
        for (i, key) in keys.iter().enumerate() {
            let Some(uploaded) = self.textures.get(key) else {
                continue;
            };
            pass.set_bind_group(0, &uploaded.bind_group, &[]);
            let i = i as u32;
            pass.draw(0..4, i..i + 1);
        }
    }

    /// The grid onto the surface, 1:1 (see the module's documentation).
    fn blit(
        &mut self,
        encoder: &mut wgpu::CommandEncoder,
        text_view: &wgpu::TextureView,
        surface_view: &wgpu::TextureView,
        margin: wgpu::Color,
    ) {
        let bindings = self.blit_bindings.get_or_insert_with(|| {
            self.device.create_bind_group(&wgpu::BindGroupDescriptor {
                label: Some("Grid Blit Bindings"),
                layout: &self.blit_layout,
                entries: &[wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(text_view),
                }],
            })
        });
        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("Grid Blit"),
            color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                view: surface_view,
                resolve_target: None,
                ops: wgpu::Operations {
                    load: wgpu::LoadOp::Clear(margin),
                    store: wgpu::StoreOp::Store,
                },
                depth_slice: None,
            })],
            ..Default::default()
        });
        grid_viewport(&mut pass, text_view);
        pass.set_pipeline(&self.blit_pipeline);
        pass.set_bind_group(0, &*bindings, &[]);
        pass.draw(0..3, 0..1);
    }

    /// Upload `region` of `image`, premultiplied, with a mip chain when it
    /// is shown smaller than its pixels; shrunk first (by halves) if it is
    /// larger than the device takes.
    fn upload(
        &self,
        queue: &wgpu::Queue,
        image: &GuiImage,
        region: [u32; 4],
        max_dim: u32,
    ) -> Uploaded {
        let pixels = image.pixels.as_ref().as_ref();
        let rgba = premultiplied(&crop(pixels, image.width, region));
        let levels = mip_chain(rgba, region[2], region[3], max_dim, image.minified);
        let (w, h) = (levels[0].1, levels[0].2);
        let texture = self.device.create_texture(&wgpu::TextureDescriptor {
            label: Some("Image"),
            size: wgpu::Extent3d {
                width: w,
                height: h,
                depth_or_array_layers: 1,
            },
            mip_level_count: levels.len() as u32,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
            view_formats: &[],
        });
        for (level, (data, lw, lh)) in levels.iter().enumerate() {
            queue.write_texture(
                wgpu::TexelCopyTextureInfo {
                    texture: &texture,
                    mip_level: level as u32,
                    origin: wgpu::Origin3d::ZERO,
                    aspect: wgpu::TextureAspect::All,
                },
                data,
                wgpu::TexelCopyBufferLayout {
                    offset: 0,
                    bytes_per_row: Some(lw * 4),
                    rows_per_image: Some(*lh),
                },
                wgpu::Extent3d {
                    width: *lw,
                    height: *lh,
                    depth_or_array_layers: 1,
                },
            );
        }
        let view = texture.create_view(&wgpu::TextureViewDescriptor::default());
        let bind_group = self.device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("Image Bindings"),
            layout: &self.image_layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(&view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::Sampler(&self.sampler),
                },
            ],
        });
        Uploaded {
            bind_group,
            source: Arc::downgrade(&image.pixels),
            bytes: levels.iter().map(|(d, _, _)| d.len()).sum(),
            mipped: levels.len() > 1,
            last_used: self.frame,
        }
    }

    /// Let go of the textures of images that are gone, and of the least
    /// recently shown ones past the budget.
    fn evict(&mut self) {
        self.textures.retain(|_, u| u.source.strong_count() > 0);
        let total: usize = self.textures.values().map(|u| u.bytes).sum();
        if total <= CACHE_BUDGET_BYTES {
            return;
        }
        let mut idle: Vec<(u64, TextureKey, usize)> = self
            .textures
            .iter()
            .filter(|(_, u)| u.last_used != self.frame)
            .map(|(k, u)| (u.last_used, *k, u.bytes))
            .collect();
        idle.sort_unstable_by_key(|(used, _, _)| *used);
        let mut over = total - CACHE_BUDGET_BYTES;
        for (_, key, bytes) in idle {
            if over == 0 {
                break;
            }
            self.textures.remove(&key);
            over = over.saturating_sub(bytes);
        }
    }

    /// The backgrounds of the cells images go under text in, one texel per
    /// cell of the grid.
    fn write_cell_backgrounds(
        &mut self,
        queue: &wgpu::Queue,
        grid: (u16, u16),
        images: &[GuiImage],
        palette: &Palette,
    ) {
        let (cols, rows) = (u32::from(grid.0.max(1)), u32::from(grid.1.max(1)));
        let size = self.cell_backgrounds.size();
        if (size.width, size.height) != (cols, rows) {
            self.cell_backgrounds = create_cell_backgrounds(&self.device, (cols, rows));
            self.grid_bindings = None;
        }
        let texels = cell_background_texels((cols, rows), images, palette);
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &self.cell_backgrounds,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            &texels,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(cols * 4),
                rows_per_image: Some(rows),
            },
            wgpu::Extent3d {
                width: cols,
                height: rows,
                depth_or_array_layers: 1,
            },
        );
    }

    fn grid_bind_group(&self, text_view: &wgpu::TextureView) -> wgpu::BindGroup {
        let cells = self
            .cell_backgrounds
            .create_view(&wgpu::TextureViewDescriptor::default());
        self.device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("Image Grid Bindings"),
            layout: &self.grid_layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(text_view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::TextureView(&cells),
                },
            ],
        })
    }
}

/// Draw in the grid's own pixels, from the surface's top-left (1:1).
fn grid_viewport(pass: &mut wgpu::RenderPass<'_>, text_view: &wgpu::TextureView) {
    let texture = text_view.texture();
    pass.set_viewport(
        0.0,
        0.0,
        texture.width() as f32,
        texture.height() as f32,
        0.0,
        1.0,
    );
}

/// Note the grid's size in pixels (the backend's text texture) for the
/// application: its exact cell size.
fn record_grid_px(shared: &SharedFrameImages, text_view: &wgpu::TextureView) {
    let texture = text_view.texture();
    lock(shared).grid_px = (texture.width(), texture.height());
}

fn create_cell_backgrounds(device: &wgpu::Device, (cols, rows): (u32, u32)) -> wgpu::Texture {
    device.create_texture(&wgpu::TextureDescriptor {
        label: Some("Image Cell Backgrounds"),
        size: wgpu::Extent3d {
            width: cols.max(1),
            height: rows.max(1),
            depth_or_array_layers: 1,
        },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: wgpu::TextureFormat::Rgba8Unorm,
        usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
        view_formats: &[],
    })
}

/// One RGBA texel per grid cell: the background of each cell an image goes
/// under text in (alpha 255), clear elsewhere.
fn cell_background_texels(
    (cols, rows): (u32, u32),
    images: &[GuiImage],
    palette: &Palette,
) -> Vec<u8> {
    let mut texels = vec![0u8; cols as usize * rows as usize * 4];
    for under in images.iter().filter_map(|i| i.under_text.as_ref()) {
        let width = usize::from(under.cols.max(1));
        for (i, color) in under.backgrounds.iter().enumerate() {
            let x = u32::from(under.col) + (i % width) as u32;
            let y = u32::from(under.row) + (i / width) as u32;
            if x >= cols || y >= rows {
                continue;
            }
            let at = (y as usize * cols as usize + x as usize) * 4;
            let [r, g, b] = palette.rgb(*color);
            texels[at..at + 4].copy_from_slice(&[r, g, b, 255]);
        }
    }
    texels
}

fn create_instance_buffer(device: &wgpu::Device, capacity: usize) -> wgpu::Buffer {
    device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("Image Pieces"),
        size: (capacity * INSTANCE_SIZE) as u64,
        usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
        mapped_at_creation: false,
    })
}

/// The image's region, cut to the image; `None` when nothing of it is left
/// or the pixels are short.
fn clamp_region(image: &GuiImage) -> Option<[u32; 4]> {
    let (w, h) = (image.width, image.height);
    if w == 0 || h == 0 || image.pixels.as_ref().as_ref().len() < w as usize * h as usize * 4 {
        return None;
    }
    let [x, y, rw, rh] = image.region;
    let (x, y) = (x.min(w), y.min(h));
    let (rw, rh) = (rw.min(w - x), rh.min(h - y));
    (rw > 0 && rh > 0).then_some([x, y, rw, rh])
}

/// The `region` (x, y, width, height) of an image `width` pixels across.
fn crop(rgba: &[u8], width: u32, region: [u32; 4]) -> Vec<u8> {
    let [x, y, w, h] = region.map(|v| v as usize);
    let stride = width as usize * 4;
    let mut out = Vec::with_capacity(w * h * 4);
    for row in y..y + h {
        let start = row * stride + x * 4;
        out.extend_from_slice(&rgba[start..start + w * 4]);
    }
    out
}

/// Straight-alpha RGBA to premultiplied, so filtering and mipmaps don't
/// bleed the color of transparent pixels into the image's edges.
fn premultiplied(rgba: &[u8]) -> Vec<u8> {
    let mut out = rgba.to_vec();
    for px in out.chunks_exact_mut(4) {
        let a = u16::from(px[3]);
        for c in &mut px[..3] {
            *c = ((u16::from(*c) * a + 127) / 255) as u8;
        }
    }
    out
}

/// Half the size (rounding down, at least 1), each pixel the average of the
/// up to 2×2 it covers.
fn half(rgba: &[u8], w: u32, h: u32) -> (Vec<u8>, u32, u32) {
    let (nw, nh) = ((w / 2).max(1), (h / 2).max(1));
    let mut out = Vec::with_capacity(nw as usize * nh as usize * 4);
    for y in 0..nh {
        for x in 0..nw {
            let mut sum = [0u32; 4];
            let mut n = 0;
            for (dx, dy) in [(0, 0), (1, 0), (0, 1), (1, 1)] {
                let (sx, sy) = (x * 2 + dx, y * 2 + dy);
                if sx < w && sy < h {
                    let i = (sy as usize * w as usize + sx as usize) * 4;
                    for (s, v) in sum.iter_mut().zip(&rgba[i..i + 4]) {
                        *s += u32::from(*v);
                    }
                    n += 1;
                }
            }
            out.extend(sum.iter().map(|s| ((s + n / 2) / n) as u8));
        }
    }
    (out, nw, nh)
}

/// The levels to upload, largest first: halved until no side exceeds
/// `max_dim`, then, with `mips`, on down to 1×1.
fn mip_chain(rgba: Vec<u8>, w: u32, h: u32, max_dim: u32, mips: bool) -> Vec<(Vec<u8>, u32, u32)> {
    let mut level = (rgba, w, h);
    while level.1 > max_dim.max(1) || level.2 > max_dim.max(1) {
        level = half(&level.0, level.1, level.2);
    }
    let mut levels = vec![level];
    if !mips {
        return levels;
    }
    loop {
        let (data, w, h) = levels.last().expect("one level");
        if *w == 1 && *h == 1 {
            break;
        }
        let next = half(data, *w, *h);
        levels.push(next);
    }
    levels
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn premultiplying_scales_color_by_alpha() {
        assert_eq!(
            premultiplied(&[255, 128, 0, 255, 255, 128, 10, 0, 200, 100, 50, 128]),
            vec![255, 128, 0, 255, 0, 0, 0, 0, 100, 50, 25, 128]
        );
    }

    #[test]
    fn a_mip_chain_halves_down_to_one_pixel() {
        let rgba = vec![200; 5 * 3 * 4];
        let levels = mip_chain(rgba, 5, 3, 8192, true);
        let sizes: Vec<_> = levels.iter().map(|(_, w, h)| (*w, *h)).collect();
        assert_eq!(sizes, vec![(5, 3), (2, 1), (1, 1)]);
        for (data, w, h) in &levels {
            assert_eq!(data.len(), (*w * *h * 4) as usize);
            assert!(data.iter().all(|&v| v == 200), "a flat image stays flat");
        }
        // Not shown smaller: one level.
        assert_eq!(mip_chain(vec![0; 5 * 3 * 4], 5, 3, 8192, false).len(), 1);
    }

    #[test]
    fn an_image_larger_than_the_device_takes_is_shrunk() {
        let rgba = vec![0; 300 * 100 * 4];
        let levels = mip_chain(rgba, 300, 100, 128, false);
        assert_eq!((levels[0].1, levels[0].2), (75, 25));
    }

    #[test]
    fn halving_averages_each_two_by_two() {
        // 2×2: black, white, white, black → mid gray.
        let rgba = [
            0, 0, 0, 255, 255, 255, 255, 255, //
            255, 255, 255, 255, 0, 0, 0, 255,
        ];
        let (out, w, h) = half(&rgba, 2, 2);
        assert_eq!((w, h), (1, 1));
        assert_eq!(out, vec![128, 128, 128, 255]);
    }

    fn image(width: u32, height: u32, region: [u32; 4]) -> GuiImage {
        let pixels: Vec<u8> = (0..width * height)
            .flat_map(|i| [i as u8, 0, 0, 255])
            .collect();
        GuiImage {
            key: 1,
            width,
            height,
            pixels: Arc::new(pixels),
            region,
            dest: [0.0; 4],
            src: [0.0; 4],
            minified: false,
            under_text: None,
        }
    }

    /// A placement's rectangle is uploaded on its own, so filtering can't
    /// reach the pixels beside it.
    #[test]
    fn only_the_placements_rectangle_is_uploaded() {
        let img = image(4, 3, [1, 1, 2, 2]);
        let region = clamp_region(&img).unwrap();
        assert_eq!(region, [1, 1, 2, 2]);
        let red: Vec<u8> = crop(img.pixels.as_ref().as_ref(), 4, region)
            .chunks(4)
            .map(|p| p[0])
            .collect();
        assert_eq!(red, vec![5, 6, 9, 10]);
        // Cut to the image; nothing left is nothing to draw.
        assert_eq!(clamp_region(&image(4, 3, [3, 2, 9, 9])), Some([3, 2, 1, 1]));
        assert_eq!(clamp_region(&image(4, 3, [4, 0, 1, 1])), None);
    }

    #[test]
    fn colors_resolve_as_the_grid_draws_them() {
        let palette = Palette {
            table: ColorTable {
                WHITE: [230, 230, 230],
                ..ColorTable::default()
            },
            reset_bg: [1, 2, 3],
        };
        assert_eq!(palette.rgb(Color::Reset), [1, 2, 3]);
        assert_eq!(palette.rgb(Color::White), [230, 230, 230]);
        assert_eq!(palette.rgb(Color::Rgb(9, 8, 7)), [9, 8, 7]);
        assert_eq!(palette.rgb(Color::Indexed(1)), [0x80, 0, 0]);
        assert_eq!(
            palette.rgb(Color::Indexed(16 + 36 + 6 + 1)),
            [0x5f, 0x5f, 0x5f]
        );
        assert_eq!(palette.rgb(Color::Indexed(255)), [0xee, 0xee, 0xee]);
    }

    #[test]
    fn cell_backgrounds_mark_only_cells_under_text() {
        let palette = Palette::default();
        let mut under = image(1, 1, [0, 0, 1, 1]);
        under.under_text = Some(UnderText {
            col: 1,
            row: 0,
            cols: 2,
            backgrounds: vec![Color::Rgb(10, 20, 30), Color::Rgb(40, 50, 60)],
        });
        let texels = cell_background_texels((3, 2), &[image(1, 1, [0, 0, 1, 1]), under], &palette);
        assert_eq!(
            texels,
            vec![
                0, 0, 0, 0, 10, 20, 30, 255, 40, 50, 60, 255, //
                0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            ]
        );
    }

    #[test]
    fn the_exact_cell_size_comes_from_the_grid() {
        let frame = FrameImages {
            grid_px: (14 * 80, 24 * 25),
            ..FrameImages::default()
        };
        assert_eq!(frame.cell_px(80, 25), Some((14, 24)));
        assert_eq!(frame.cell_px(0, 25), None);
    }
}
