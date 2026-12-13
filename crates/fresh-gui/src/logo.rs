//! The application logo, drawn as a real image over the cell grid.
//!
//! The renderer is a character grid; an icon squeezed into cells would be a
//! blur of block glyphs. Instead the post-processing step that copies the
//! composited text to the window (`ratatui_wgpu`'s default blit) is wrapped:
//! after the blit, a second pass draws the logo as one textured quad, alpha
//! blended, at a pixel rectangle the title bar chooses.
//!
//! The icon is resampled on the CPU to the exact pixel size it is shown at
//! (an area average, so 256 px down to ~16–32 px keeps its shape) and read
//! back texel-for-pixel in the shader, so there is no sampler filtering to
//! soften it.

use std::num::NonZeroU64;

use ratatui_wgpu::shaders::DefaultPostProcessor;
use ratatui_wgpu::wgpu;
use ratatui_wgpu::PostProcessor;
use wgpu::{
    BindGroup, BindGroupLayout, Buffer, CommandEncoder, Device, Queue, RenderPipeline,
    SurfaceConfiguration, Texture, TextureView,
};

/// Where the logo goes, in physical surface pixels. `size` is the side of
/// the (square) image.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct LogoPlacement {
    pub x: u32,
    pub y: u32,
    pub size: u32,
}

/// The default blit, then the logo on top of it.
pub struct LogoPostProcessor {
    inner: DefaultPostProcessor,
    device: Device,
    /// The source image, straight (not premultiplied) RGBA.
    source: Option<(Vec<u8>, u32, u32)>,
    pipeline: RenderPipeline,
    layout: BindGroupLayout,
    uniforms: Buffer,
    /// The resampled texture and its bind group, for one size.
    texture: Option<(u32, Texture, BindGroup)>,
    srgb: bool,
    /// What the next frame should show.
    wanted: Option<LogoPlacement>,
    /// What the last processed frame showed.
    shown: Option<LogoPlacement>,
}

impl LogoPostProcessor {
    /// Show the logo at `placement`, or hide it. Takes effect on the next
    /// flush ([`PostProcessor::needs_update`] makes that flush present).
    /// Returns whether this changed what was asked for.
    pub fn set_logo(&mut self, placement: Option<LogoPlacement>) -> bool {
        let placement = placement.filter(|p| p.size > 0 && self.source.is_some());
        let changed = placement != self.wanted;
        self.wanted = placement;
        changed
    }

    fn ensure_texture(&mut self, queue: &Queue, size: u32) {
        if self.texture.as_ref().is_some_and(|(s, ..)| *s == size) {
            return;
        }
        let Some((rgba, w, h)) = &self.source else {
            return;
        };
        let pixels = resample(rgba, *w, *h, size);
        let format = if self.srgb {
            wgpu::TextureFormat::Rgba8UnormSrgb
        } else {
            wgpu::TextureFormat::Rgba8Unorm
        };
        let extent = wgpu::Extent3d {
            width: size,
            height: size,
            depth_or_array_layers: 1,
        };
        let texture = self.device.create_texture(&wgpu::TextureDescriptor {
            label: Some("Fresh Logo"),
            size: extent,
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format,
            usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
            view_formats: &[],
        });
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &texture,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            &pixels,
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(size * 4),
                rows_per_image: Some(size),
            },
            extent,
        );
        let view = texture.create_view(&wgpu::TextureViewDescriptor::default());
        let bind = self.device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("Fresh Logo Bindings"),
            layout: &self.layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(&view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: self.uniforms.as_entire_binding(),
                },
            ],
        });
        self.texture = Some((size, texture, bind));
    }
}

/// `x, y, w, h` of the logo, then the surface's `w, h`, padded to 32 bytes.
const UNIFORM_SIZE: u64 = 32;

const SHADER: &str = r#"
struct Uniforms {
    rect: vec4<f32>,
    screen: vec2<f32>,
    _pad: vec2<f32>,
}

@group(0) @binding(0) var logo: texture_2d<f32>;
@group(0) @binding(1) var<uniform> u: Uniforms;

@vertex
fn vs_main(@builtin(vertex_index) i: u32) -> @builtin(position) vec4<f32> {
    let corner = vec2<f32>(f32(i & 1u), f32((i >> 1u) & 1u));
    let px = u.rect.xy + corner * u.rect.zw;
    let ndc = px / u.screen * 2.0 - 1.0;
    return vec4<f32>(ndc.x, -ndc.y, 0.0, 1.0);
}

@fragment
fn fs_main(@builtin(position) pos: vec4<f32>) -> @location(0) vec4<f32> {
    let dims = vec2<i32>(textureDimensions(logo));
    let texel = clamp(vec2<i32>(floor(pos.xy - u.rect.xy)), vec2<i32>(0), dims - 1);
    return textureLoad(logo, texel, 0);
}
"#;

impl PostProcessor for LogoPostProcessor {
    type UserData = ();

    fn compile(
        device: &Device,
        text_view: &TextureView,
        surface_config: &SurfaceConfiguration,
        _user_data: (),
    ) -> Self {
        let inner = DefaultPostProcessor::compile(device, text_view, surface_config, ());
        let source = crate::decode_png_rgba(crate::ICON_PNG).map(|(mut rgba, w, h)| {
            clear_corners(&mut rgba, w, h);
            (rgba, w, h)
        });
        if source.is_none() {
            tracing::warn!("could not decode the embedded icon; no title bar logo");
        }

        let layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("Fresh Logo Layout"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: false },
                        view_dimension: wgpu::TextureViewDimension::D2,
                        multisampled: false,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::VERTEX | wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Buffer {
                        ty: wgpu::BufferBindingType::Uniform,
                        has_dynamic_offset: false,
                        min_binding_size: NonZeroU64::new(UNIFORM_SIZE),
                    },
                    count: None,
                },
            ],
        });
        let uniforms = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("Fresh Logo Uniforms"),
            size: UNIFORM_SIZE,
            usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::UNIFORM,
            mapped_at_creation: false,
        });
        let shader = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("Fresh Logo Shader"),
            source: wgpu::ShaderSource::Wgsl(SHADER.into()),
        });
        let pipeline_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("Fresh Logo Pipeline Layout"),
            bind_group_layouts: &[&layout],
            immediate_size: 0,
        });
        let pipeline = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("Fresh Logo Pipeline"),
            layout: Some(&pipeline_layout),
            vertex: wgpu::VertexState {
                module: &shader,
                entry_point: Some("vs_main"),
                compilation_options: wgpu::PipelineCompilationOptions::default(),
                buffers: &[],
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
                    blend: Some(wgpu::BlendState::ALPHA_BLENDING),
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            multiview_mask: None,
            cache: None,
        });

        Self {
            inner,
            device: device.clone(),
            source,
            pipeline,
            layout,
            uniforms,
            texture: None,
            srgb: surface_config.format.is_srgb(),
            wanted: None,
            shown: None,
        }
    }

    fn resize(
        &mut self,
        device: &Device,
        text_view: &TextureView,
        surface_config: &SurfaceConfiguration,
    ) {
        self.inner.resize(device, text_view, surface_config);
        let srgb = surface_config.format.is_srgb();
        if srgb != self.srgb {
            self.srgb = srgb;
            self.texture = None;
        }
    }

    fn process(
        &mut self,
        encoder: &mut CommandEncoder,
        queue: &Queue,
        text_view: &TextureView,
        surface_config: &SurfaceConfiguration,
        surface_view: &TextureView,
    ) {
        self.inner
            .process(encoder, queue, text_view, surface_config, surface_view);
        self.shown = self.wanted;
        let Some(p) = self.wanted else { return };
        self.ensure_texture(queue, p.size);
        let Some((_, _, bind)) = &self.texture else {
            return;
        };

        let mut data = [0u8; UNIFORM_SIZE as usize];
        let values = [
            p.x as f32,
            p.y as f32,
            p.size as f32,
            p.size as f32,
            surface_config.width.max(1) as f32,
            surface_config.height.max(1) as f32,
            0.0,
            0.0,
        ];
        for (chunk, v) in data.chunks_exact_mut(4).zip(values) {
            chunk.copy_from_slice(&v.to_ne_bytes());
        }
        queue.write_buffer(&self.uniforms, 0, &data);

        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("Fresh Logo Pass"),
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
        pass.set_pipeline(&self.pipeline);
        pass.set_bind_group(0, bind, &[]);
        pass.draw(0..4, 0..1);
    }

    fn needs_update(&self) -> bool {
        self.wanted != self.shown
    }
}

/// Make the background outside the icon's rounded tile transparent.
///
/// The shipped icon is opaque: a rounded tile on a flat square of
/// background. Over a title bar that square would show as a box round the
/// tile, so it is flood-filled away from each corner, as far as the color
/// stays close to the corner's own.
pub fn clear_corners(rgba: &mut [u8], w: u32, h: u32) {
    const TOLERANCE: i32 = 24;
    let (w, h) = (w as usize, h as usize);
    if w == 0 || h == 0 || rgba.len() < w * h * 4 {
        return;
    }
    let mut stack = Vec::new();
    for &(cx, cy) in &[(0, 0), (w - 1, 0), (0, h - 1), (w - 1, h - 1)] {
        let i = (cy * w + cx) * 4;
        if rgba[i + 3] == 0 {
            continue;
        }
        let key = [rgba[i] as i32, rgba[i + 1] as i32, rgba[i + 2] as i32];
        stack.push((cx, cy));
        while let Some((x, y)) = stack.pop() {
            let i = (y * w + x) * 4;
            if rgba[i + 3] == 0 {
                continue;
            }
            let diff: i32 = (0..3).map(|c| (rgba[i + c] as i32 - key[c]).abs()).sum();
            if diff > TOLERANCE {
                continue;
            }
            rgba[i + 3] = 0;
            if x > 0 {
                stack.push((x - 1, y));
            }
            if x + 1 < w {
                stack.push((x + 1, y));
            }
            if y > 0 {
                stack.push((x, y - 1));
            }
            if y + 1 < h {
                stack.push((x, y + 1));
            }
        }
    }
}

/// Area-average `rgba` (`w`×`h`, straight alpha) down or up to a `size`×`size`
/// square. Averages in premultiplied space so transparent pixels do not
/// darken the edges, then un-premultiplies.
pub fn resample(rgba: &[u8], w: u32, h: u32, size: u32) -> Vec<u8> {
    let size = size.max(1);
    let mut out = vec![0u8; (size * size * 4) as usize];
    if w == 0 || h == 0 || rgba.len() < (w * h * 4) as usize {
        return out;
    }
    let sx = w as f64 / size as f64;
    let sy = h as f64 / size as f64;
    for oy in 0..size {
        let y0 = oy as f64 * sy;
        let y1 = y0 + sy;
        for ox in 0..size {
            let x0 = ox as f64 * sx;
            let x1 = x0 + sx;
            let mut acc = [0f64; 4];
            let mut total = 0f64;
            let mut y = y0.floor() as u32;
            while (y as f64) < y1 && y < h {
                let wy = (y1.min(y as f64 + 1.0) - y0.max(y as f64)).max(0.0);
                let mut x = x0.floor() as u32;
                while (x as f64) < x1 && x < w {
                    let wx = (x1.min(x as f64 + 1.0) - x0.max(x as f64)).max(0.0);
                    let weight = wx * wy;
                    let i = ((y * w + x) * 4) as usize;
                    let a = rgba[i + 3] as f64 / 255.0;
                    for c in 0..3 {
                        acc[c] += rgba[i + c] as f64 * a * weight;
                    }
                    acc[3] += a * weight;
                    total += weight;
                    x += 1;
                }
                y += 1;
            }
            let o = ((oy * size + ox) * 4) as usize;
            if total > 0.0 && acc[3] > 0.0 {
                let alpha = acc[3] / total;
                for c in 0..3 {
                    out[o + c] = (acc[c] / acc[3]).round().clamp(0.0, 255.0) as u8;
                }
                out[o + 3] = (alpha * 255.0).round().clamp(0.0, 255.0) as u8;
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resample_averages_and_keeps_opaque_color() {
        // 2×2 opaque red → 1×1 opaque red.
        let src = [255, 0, 0, 255].repeat(4);
        assert_eq!(resample(&src, 2, 2, 1), vec![255, 0, 0, 255]);
    }

    #[test]
    fn resample_ignores_transparent_color() {
        // Half transparent black, half opaque white: the color stays white,
        // the alpha halves (premultiplied averaging).
        let mut src = Vec::new();
        src.extend_from_slice(&[0, 0, 0, 0]);
        src.extend_from_slice(&[255, 255, 255, 255]);
        assert_eq!(resample(&src, 2, 1, 1), vec![255, 255, 255, 128]);
    }

    #[test]
    fn resample_embedded_icon_to_title_bar_size() {
        let (mut rgba, w, h) = crate::decode_png_rgba(crate::ICON_PNG).expect("icon decodes");
        clear_corners(&mut rgba, w, h);
        let out = resample(&rgba, w, h, 20);
        assert_eq!(out.len(), 20 * 20 * 4);
        // The center of the icon is opaque; a corner of the rounded square
        // is not.
        let at = |x: usize, y: usize| out[(y * 20 + x) * 4 + 3];
        assert!(at(10, 10) > 200);
        assert!(at(0, 0) < 128);
    }
}
