//! Pictures over the cells: a post-processing pass for the wgpu backend.
//!
//! The renderer (`crate::renderer`) draws the cell grid into a texture, then hands it to a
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
//! ([`FrameImages::set_background`](frame::FrameImages::set_background)).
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
//! The application sets the frame's images on the shared
//! [`FrameImages`](frame::FrameImages) while it renders; the backend's flush
//! that follows runs this pass. Last of all it draws the title bar's logo
//! ([`ImagePass::set_logo`]). The module's parts: what is handed over
//! (`frame`), the CPU side of an upload (`pixels`), the shaders (`image.wgsl`,
//! `blit.wgsl`), and the GPU pass here.

mod frame;
mod pixels;

pub use frame::{lock, GuiImage, Palette, Pixels, SharedFrameImages, UnderText};

use std::collections::HashMap;
use std::mem::size_of;
use std::sync::{Arc, Weak};

use crate::renderer::wgpu;
use crate::renderer::PostProcessor;

use crate::logo::{LogoLayer, LogoPlacement};
use frame::TextureKey;
use pixels::{cell_background_texels, clamp_region, crop, mip_chain, premultiplied};

/// GPU memory kept for images no frame shows, past which the least recently
/// shown go.
const CACHE_BUDGET_BYTES: usize = 192 << 20;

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

/// The pictures' shader (`__USE_SRGB__` filled in for the surface).
const SHADER: &str = include_str!("image.wgsl");

/// The grid's blit (`__USE_SRGB__` filled in for the surface).
const BLIT_SHADER: &str = include_str!("blit.wgsl");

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

fn create_instance_buffer(device: &wgpu::Device, capacity: usize) -> wgpu::Buffer {
    device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("Image Pieces"),
        size: (capacity * INSTANCE_SIZE) as u64,
        usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
        mapped_at_creation: false,
    })
}
