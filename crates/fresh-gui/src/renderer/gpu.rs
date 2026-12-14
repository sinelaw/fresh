//! The GPU half: the text texture the grid is drawn into, the glyph atlas
//! texture, and the two pipelines that draw rectangles and glyph tiles.

use std::mem::size_of;

use wgpu::util::DeviceExt;

use super::atlas::AtlasRect;

/// The glyph atlas texture's smallest size (both sides); larger for large
/// cells (see the builder), never past the device's largest.
pub(crate) const ATLAS_SIZE: u32 = 2048;

/// The largest the atlas is made for a large cell (64 MB of RGBA).
pub(crate) const MAX_ATLAS_SIZE: u32 = 4096;

/// The text texture's format: sRGB values stored as they are, blended as
/// they are (the post-processor converts for an sRGB surface).
pub const TEXT_FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Rgba8Unorm;

const RECT_SIZE: usize = 4 * size_of::<f32>() + size_of::<u32>();
const GLYPH_SIZE: usize = 4 * size_of::<f32>() + 3 * size_of::<u32>();

/// What one flush draws, as the GPU reads it.
#[derive(Default)]
pub(crate) struct Instances {
    /// Backgrounds, then lines (underline, strike-through), over the glyphs.
    rects: Vec<u8>,
    backgrounds: u32,
    lines: Vec<u8>,
    glyphs: Vec<u8>,
}

fn push_rect(out: &mut Vec<u8>, rect: [f32; 4]) {
    for v in rect {
        out.extend_from_slice(&v.to_ne_bytes());
    }
}

impl Instances {
    pub fn clear(&mut self) {
        self.rects.clear();
        self.backgrounds = 0;
        self.lines.clear();
        self.glyphs.clear();
    }

    /// A cell background: `rect` is x, y, width, height in pixels.
    pub fn background(&mut self, rect: [f32; 4], color: u32) {
        push_rect(&mut self.rects, rect);
        self.rects.extend_from_slice(&color.to_ne_bytes());
        self.backgrounds += 1;
    }

    /// An underline or strike-through, drawn over the glyphs.
    pub fn line(&mut self, rect: [f32; 4], color: u32) {
        push_rect(&mut self.lines, rect);
        self.lines.extend_from_slice(&color.to_ne_bytes());
    }

    /// A glyph tile at `rect`, from the atlas at `atlas`: monochrome (drawn
    /// in `color`) or in its own colors (`color`'s alpha only).
    pub fn glyph(&mut self, rect: [f32; 4], atlas: [u32; 2], color: u32, color_glyph: bool) {
        push_rect(&mut self.glyphs, rect);
        let x = atlas[0] | if color_glyph { 1 << 31 } else { 0 };
        for v in [x, atlas[1], color] {
            self.glyphs.extend_from_slice(&v.to_ne_bytes());
        }
    }

    /// Each background's x and width, and color.
    #[cfg(test)]
    pub fn backgrounds(&self) -> Vec<([f32; 2], u32)> {
        let f = |b: &[u8]| f32::from_ne_bytes(b.try_into().unwrap());
        self.rects
            .chunks(RECT_SIZE)
            .map(|r| {
                (
                    [f(&r[0..4]), f(&r[8..12])],
                    u32::from_ne_bytes(r[16..20].try_into().unwrap()),
                )
            })
            .collect()
    }

    #[cfg(test)]
    pub fn background_count(&self) -> u32 {
        self.backgrounds
    }

    pub fn glyph_count(&self) -> u32 {
        (self.glyphs.len() / GLYPH_SIZE) as u32
    }

    pub fn line_count(&self) -> u32 {
        (self.lines.len() / RECT_SIZE) as u32
    }
}

/// A vertex buffer that grows as needed.
struct InstanceBuffer {
    buffer: wgpu::Buffer,
    label: &'static str,
}

impl InstanceBuffer {
    fn new(device: &wgpu::Device, label: &'static str, size: u64) -> Self {
        Self {
            buffer: create_vertex_buffer(device, label, size),
            label,
        }
    }

    fn write(&mut self, device: &wgpu::Device, queue: &wgpu::Queue, data: &[&[u8]]) {
        let len: usize = data.iter().map(|d| d.len()).sum();
        if len as u64 > self.buffer.size() {
            let size = (len as u64).next_power_of_two();
            self.buffer = create_vertex_buffer(device, self.label, size);
        }
        let mut offset = 0;
        for d in data {
            if !d.is_empty() {
                queue.write_buffer(&self.buffer, offset, d);
                offset += d.len() as u64;
            }
        }
    }
}

fn create_vertex_buffer(device: &wgpu::Device, label: &str, size: u64) -> wgpu::Buffer {
    device.create_buffer(&wgpu::BufferDescriptor {
        label: Some(label),
        size: size.max(256),
        usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
        mapped_at_creation: false,
    })
}

pub(crate) struct GpuText {
    rect_pipeline: wgpu::RenderPipeline,
    glyph_pipeline: wgpu::RenderPipeline,
    bindings: wgpu::BindGroup,
    uniforms: wgpu::Buffer,
    atlas: wgpu::Texture,
    text_view: wgpu::TextureView,
    rects: InstanceBuffer,
    glyphs: InstanceBuffer,
}

impl GpuText {
    /// The pipelines, an atlas `atlas_size` square and a text texture
    /// `width` × `height`.
    pub fn new(device: &wgpu::Device, atlas_size: u32, width: u32, height: u32) -> Self {
        let shader = device.create_shader_module(wgpu::include_wgsl!("text.wgsl"));
        let layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("Grid Text Bindings Layout"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::VERTEX,
                    ty: wgpu::BindingType::Buffer {
                        ty: wgpu::BufferBindingType::Uniform,
                        has_dynamic_offset: false,
                        min_binding_size: None,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: false },
                        view_dimension: wgpu::TextureViewDimension::D2,
                        multisampled: false,
                    },
                    count: None,
                },
            ],
        });
        let uniforms = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("Grid Text Uniforms"),
            contents: &uniform_bytes(width, height),
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
        });
        let atlas = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("Glyph Atlas"),
            size: wgpu::Extent3d {
                width: atlas_size,
                height: atlas_size,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: wgpu::TextureFormat::Rgba8Unorm,
            usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
            view_formats: &[],
        });
        let atlas_view = atlas.create_view(&wgpu::TextureViewDescriptor::default());
        let bindings = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("Grid Text Bindings"),
            layout: &layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: uniforms.as_entire_binding(),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::TextureView(&atlas_view),
                },
            ],
        });
        let pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("Grid Text Pipeline Layout"),
            bind_group_layouts: &[&layout],
            immediate_size: 0,
        });
        let pipeline = |label, vs, fs, stride, attributes: &[wgpu::VertexAttribute]| {
            device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
                label: Some(label),
                layout: Some(&pipeline_layout),
                vertex: wgpu::VertexState {
                    module: &shader,
                    entry_point: Some(vs),
                    compilation_options: wgpu::PipelineCompilationOptions::default(),
                    buffers: &[wgpu::VertexBufferLayout {
                        array_stride: stride as u64,
                        step_mode: wgpu::VertexStepMode::Instance,
                        attributes,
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
                    entry_point: Some(fs),
                    compilation_options: wgpu::PipelineCompilationOptions::default(),
                    targets: &[Some(wgpu::ColorTargetState {
                        format: TEXT_FORMAT,
                        blend: Some(wgpu::BlendState::ALPHA_BLENDING),
                        write_mask: wgpu::ColorWrites::ALL,
                    })],
                }),
                multiview_mask: None,
                cache: None,
            })
        };
        let rect_pipeline = pipeline(
            "Grid Rect Pipeline",
            "rect_vs",
            "rect_fs",
            RECT_SIZE,
            &wgpu::vertex_attr_array![0 => Float32x4, 1 => Uint32],
        );
        let glyph_pipeline = pipeline(
            "Grid Glyph Pipeline",
            "glyph_vs",
            "glyph_fs",
            GLYPH_SIZE,
            &wgpu::vertex_attr_array![0 => Float32x4, 1 => Uint32x2, 2 => Uint32],
        );
        Self {
            rect_pipeline,
            glyph_pipeline,
            bindings,
            uniforms,
            atlas,
            text_view: create_text_view(device, width, height),
            rects: InstanceBuffer::new(device, "Grid Rects", 1 << 16),
            glyphs: InstanceBuffer::new(device, "Grid Glyphs", 1 << 16),
        }
    }

    /// The text texture: the grid, drawn.
    pub fn text_view(&self) -> &wgpu::TextureView {
        &self.text_view
    }

    /// A new text texture, `width` × `height`, cleared.
    pub fn resize(&mut self, device: &wgpu::Device, queue: &wgpu::Queue, width: u32, height: u32) {
        self.text_view = create_text_view(device, width, height);
        queue.write_buffer(&self.uniforms, 0, &uniform_bytes(width, height));
    }

    /// Put a glyph's tile (premultiplied RGBA, `rect`'s size) at `rect`.
    pub fn upload(&self, queue: &wgpu::Queue, rect: AtlasRect, coverage: &[u8]) {
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &self.atlas,
                mip_level: 0,
                origin: wgpu::Origin3d {
                    x: rect.x,
                    y: rect.y,
                    z: 0,
                },
                aspect: wgpu::TextureAspect::All,
            },
            coverage,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(rect.width * 4),
                rows_per_image: Some(rect.height),
            },
            wgpu::Extent3d {
                width: rect.width,
                height: rect.height,
                depth_or_array_layers: 1,
            },
        );
    }

    /// Draw `instances` into the text texture, over what it holds.
    pub fn draw(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        encoder: &mut wgpu::CommandEncoder,
        instances: &Instances,
    ) {
        let backgrounds = instances.backgrounds;
        let lines = instances.line_count();
        let glyphs = instances.glyph_count();
        if backgrounds + lines + glyphs == 0 {
            return;
        }
        self.rects
            .write(device, queue, &[&instances.rects, &instances.lines]);
        self.glyphs.write(device, queue, &[&instances.glyphs]);
        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("Grid Text Pass"),
            color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                view: &self.text_view,
                resolve_target: None,
                ops: wgpu::Operations {
                    load: wgpu::LoadOp::Load,
                    store: wgpu::StoreOp::Store,
                },
                depth_slice: None,
            })],
            ..Default::default()
        });
        pass.set_bind_group(0, &self.bindings, &[]);
        pass.set_pipeline(&self.rect_pipeline);
        pass.set_vertex_buffer(0, self.rects.buffer.slice(..));
        pass.draw(0..4, 0..backgrounds);
        if glyphs > 0 {
            pass.set_pipeline(&self.glyph_pipeline);
            pass.set_vertex_buffer(0, self.glyphs.buffer.slice(..));
            pass.draw(0..4, 0..glyphs);
        }
        if lines > 0 {
            pass.set_pipeline(&self.rect_pipeline);
            pass.set_vertex_buffer(0, self.rects.buffer.slice(..));
            pass.draw(0..4, backgrounds..backgrounds + lines);
        }
    }
}

fn uniform_bytes(width: u32, height: u32) -> [u8; 16] {
    let mut bytes = [0u8; 16];
    bytes[0..4].copy_from_slice(&(width as f32).to_ne_bytes());
    bytes[4..8].copy_from_slice(&(height as f32).to_ne_bytes());
    bytes
}

fn create_text_view(device: &wgpu::Device, width: u32, height: u32) -> wgpu::TextureView {
    device
        .create_texture(&wgpu::TextureDescriptor {
            label: Some("Grid Text"),
            size: wgpu::Extent3d {
                width: width.max(1),
                height: height.max(1),
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: TEXT_FORMAT,
            usage: wgpu::TextureUsages::TEXTURE_BINDING
                | wgpu::TextureUsages::RENDER_ATTACHMENT
                | wgpu::TextureUsages::COPY_SRC,
            view_formats: &[],
        })
        .create_view(&wgpu::TextureViewDescriptor::default())
}
