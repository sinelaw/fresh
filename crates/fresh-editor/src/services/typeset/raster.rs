//! `typesetRender`'s preview: one page drawn as pixels from the same items
//! the PDF is written from, so the dialog shows the page as it will print,
//! with no program run to draw it.

use super::fonts::Fonts;
use super::images;
use fresh_core::typeset::{TypesetItem, TypesetPage};
use rustybuzz::ttf_parser;
use std::collections::HashMap;

/// Largest picture drawn, a side, in pixels.
const MAX_SIDE: u32 = 4096;

/// `page` drawn `width` pixels wide, as a PNG.
pub fn png(
    fonts: &Fonts,
    page: &TypesetPage,
    width: u32,
    sources: &[String],
) -> Result<Vec<u8>, String> {
    let scale = width.clamp(16, MAX_SIDE) as f32 / page.width.max(1.0);
    let w = (page.width * scale).round() as u32;
    let h = ((page.height * scale).round() as u32).clamp(1, MAX_SIDE);
    let mut pm = tiny_skia::Pixmap::new(w.max(1), h).ok_or("no room for the picture")?;
    pm.fill(tiny_skia::Color::WHITE);
    let mut outlines: HashMap<(u32, u16), Option<tiny_skia::Path>> = HashMap::new();
    let mut pictures: HashMap<u32, Option<tiny_skia::Pixmap>> = HashMap::new();
    for item in &page.items {
        match item {
            TypesetItem::Rect { x, y, w, h, color } => {
                // As a path: tiny-skia's smoothed `fill_rect` trips on a
                // rule thinner than a pixel.
                if let Some(r) =
                    tiny_skia::Rect::from_xywh(x * scale, y * scale, w * scale, h * scale)
                {
                    let path = tiny_skia::PathBuilder::from_rect(r);
                    pm.fill_path(
                        &path,
                        &paint(color),
                        tiny_skia::FillRule::Winding,
                        tiny_skia::Transform::identity(),
                        None,
                    );
                }
            }
            TypesetItem::Glyphs {
                font,
                size,
                x,
                y,
                color,
                glyphs,
                ..
            } => {
                let Some(face) = fonts.faces.get(*font as usize) else {
                    continue;
                };
                let Some(parsed) = face.parse() else {
                    continue;
                };
                let paint = paint(color);
                let k = size / face.upem * scale;
                let mut pen = *x;
                for &(gid, adv, xo, yo, _) in glyphs {
                    let path = outlines.entry((*font, gid)).or_insert_with(|| {
                        let mut b = Outline(tiny_skia::PathBuilder::new());
                        parsed.outline_glyph(ttf_parser::GlyphId(gid), &mut b)?;
                        b.0.finish()
                    });
                    if let Some(path) = path {
                        let t = tiny_skia::Transform::from_row(
                            k,
                            0.0,
                            0.0,
                            -k,
                            (pen + xo * size) * scale,
                            (y - yo * size) * scale,
                        );
                        pm.fill_path(path, &paint, tiny_skia::FillRule::Winding, t, None);
                    }
                    pen += adv * size;
                }
            }
            TypesetItem::Image { x, y, w, h, image } => {
                let picture = pictures.entry(*image).or_insert_with(|| {
                    let src = sources.get(*image as usize)?;
                    pixmap(&images::decode(&images::bytes(src)?)?)
                });
                if let Some(p) = picture {
                    let sx = w * scale / p.width() as f32;
                    let sy = h * scale / p.height() as f32;
                    let paint = tiny_skia::PixmapPaint {
                        quality: tiny_skia::FilterQuality::Bicubic,
                        ..Default::default()
                    };
                    pm.draw_pixmap(
                        0,
                        0,
                        p.as_ref(),
                        &paint,
                        tiny_skia::Transform::from_row(sx, 0.0, 0.0, sy, x * scale, y * scale),
                        None,
                    );
                }
            }
            TypesetItem::Link { .. } | TypesetItem::Anchor { .. } => {}
        }
    }
    encode(&pm)
}

fn paint(color: &str) -> tiny_skia::Paint<'static> {
    let (r, g, b) = super::pdf::rgb(color);
    // Anti-aliased, as a paint is by default.
    let mut p = tiny_skia::Paint::default();
    p.set_color_rgba8((r * 255.0) as u8, (g * 255.0) as u8, (b * 255.0) as u8, 255);
    p
}

/// RGBA pixels as a pixmap (premultiplied).
fn pixmap(rgba: &crate::services::terminal::graphics::image::Rgba) -> Option<tiny_skia::Pixmap> {
    let mut data = Vec::with_capacity(rgba.pixels.len());
    for px in rgba.pixels.chunks_exact(4) {
        let a = u16::from(px[3]);
        let pre = |c: u8| ((u16::from(c) * a + 127) / 255) as u8;
        data.extend_from_slice(&[pre(px[0]), pre(px[1]), pre(px[2]), px[3]]);
    }
    tiny_skia::Pixmap::from_vec(data, tiny_skia::IntSize::from_wh(rgba.width, rgba.height)?)
}

/// A pixmap (opaque: the page is) as a PNG.
fn encode(pm: &tiny_skia::Pixmap) -> Result<Vec<u8>, String> {
    let mut rgb = Vec::with_capacity(pm.width() as usize * pm.height() as usize * 3);
    for px in pm.data().chunks_exact(4) {
        rgb.extend_from_slice(&px[..3]);
    }
    let mut out = Vec::new();
    {
        let mut enc = png::Encoder::new(&mut out, pm.width(), pm.height());
        enc.set_color(png::ColorType::Rgb);
        enc.set_depth(png::BitDepth::Eight);
        enc.set_compression(png::Compression::Fast);
        let mut w = enc.write_header().map_err(|e| e.to_string())?;
        w.write_image_data(&rgb).map_err(|e| e.to_string())?;
    }
    Ok(out)
}

struct Outline(tiny_skia::PathBuilder);

impl ttf_parser::OutlineBuilder for Outline {
    fn move_to(&mut self, x: f32, y: f32) {
        self.0.move_to(x, y);
    }
    fn line_to(&mut self, x: f32, y: f32) {
        self.0.line_to(x, y);
    }
    fn quad_to(&mut self, x1: f32, y1: f32, x: f32, y: f32) {
        self.0.quad_to(x1, y1, x, y);
    }
    fn curve_to(&mut self, x1: f32, y1: f32, x2: f32, y2: f32, x: f32, y: f32) {
        self.0.cubic_to(x1, y1, x2, y2, x, y);
    }
    fn close(&mut self) {
        self.0.close();
    }
}
