//! Color glyphs (emoji) to RGBA tiles, with no GPU.
//!
//! Two kinds: COLR (v0 layers and v1 paint graphs: solid fills, linear,
//! radial and sweep gradients, clips, layers, transforms) and bitmaps (CBDT
//! and sbix PNGs, or premultiplied BGRA). Tiles are premultiplied RGBA, the
//! size and place of a monochrome glyph's ([`RasterParams`]). Composite
//! modes beyond Porter-Duff, `Screen` and `Multiply` are drawn as
//! source-over.

use rustybuzz::ttf_parser::colr::{CompositeMode, GradientExtend, Paint, Painter};
use rustybuzz::ttf_parser::{
    self, GlyphId, OutlineBuilder, RasterImageFormat, RgbaColor, Transform,
};
use rustybuzz::Face;

use super::raster::{Canvas, RasterParams};

/// Whether `face` draws `glyph` in color (COLR) or as a color bitmap
/// (CBDT/sbix) rather than as an outline.
pub(crate) fn is_color(face: &Face<'_>, glyph: u16) -> bool {
    let tables = face.tables();
    (tables.colr.is_some() && face.is_color_glyph(GlyphId(glyph)))
        || ((tables.cbdt.is_some() || tables.sbix.is_some())
            && face.glyph_bounding_box(GlyphId(glyph)).is_none())
}

/// The glyph in color, premultiplied RGBA; `None` if it is not a color
/// glyph or draws nothing.
pub(crate) fn rasterize_color(
    face: &Face<'_>,
    glyph: u16,
    params: &RasterParams,
) -> Option<Vec<u8>> {
    let id = GlyphId(glyph);
    let tile = if face.tables().colr.is_some() && face.is_color_glyph(id) {
        let mut painter = ColrPainter::new(face, params);
        face.paint_color_glyph(id, 0, RgbaColor::new(255, 255, 255, 255), &mut painter)?;
        painter.finish()
    } else {
        let em = face.units_per_em() as f32 * params.scale;
        let image =
            face.glyph_raster_image(id, em.round().clamp(1.0, f32::from(u16::MAX)) as u16)?;
        bitmap(&image, params, em)?
    };
    tile.chunks(4).any(|p| p[3] != 0).then_some(tile)
}

/// An affine transform, as ttf-parser's: x' = a x + c y + e, y' = b x + d y + f.
#[derive(Clone, Copy)]
struct Affine(Transform);

impl Affine {
    fn apply(&self, x: f32, y: f32) -> (f32, f32) {
        let t = &self.0;
        (t.a * x + t.c * y + t.e, t.b * x + t.d * y + t.f)
    }

    /// `self` after `inner`.
    fn then(&self, inner: Transform) -> Affine {
        Affine(Transform::combine(self.0, inner))
    }

    fn invert(&self) -> Option<Affine> {
        let t = &self.0;
        let det = t.a * t.d - t.b * t.c;
        if det.abs() < 1e-12 {
            return None;
        }
        let (a, b, c, d) = (t.d / det, -t.b / det, -t.c / det, t.a / det);
        Some(Affine(Transform::new(
            a,
            b,
            c,
            d,
            -(a * t.e + c * t.f),
            -(b * t.e + d * t.f),
        )))
    }
}

/// Collects an outline as lines in pixels, through a transform.
struct Lines {
    transform: Affine,
    lines: Vec<((f32, f32), (f32, f32))>,
    start: (f32, f32),
    last: (f32, f32),
}

impl Lines {
    fn new(transform: Affine) -> Self {
        Self {
            transform,
            lines: Vec::new(),
            start: (0.0, 0.0),
            last: (0.0, 0.0),
        }
    }

    fn to(&mut self, p: (f32, f32)) {
        self.lines.push((self.last, p));
        self.last = p;
    }

    fn curve(&mut self, points: &[(f32, f32)]) {
        let length: f32 = points
            .windows(2)
            .map(|w| (w[1].0 - w[0].0).hypot(w[1].1 - w[0].1))
            .sum();
        let n = ((length / 2.0).ceil() as usize).clamp(1, 64);
        for i in 1..=n {
            let t = i as f32 / n as f32;
            let mut p = points.to_vec();
            while p.len() > 1 {
                p = p
                    .windows(2)
                    .map(|w| {
                        (
                            w[0].0 + (w[1].0 - w[0].0) * t,
                            w[0].1 + (w[1].1 - w[0].1) * t,
                        )
                    })
                    .collect();
            }
            self.to(p[0]);
        }
    }

    fn mask(&self, width: u32, height: u32) -> Vec<f32> {
        let mut canvas = Canvas::new(width, height);
        for &(a, b) in &self.lines {
            canvas.line(a, b);
        }
        canvas
            .coverage()
            .into_iter()
            .map(|c| f32::from(c) / 255.0)
            .collect()
    }
}

impl OutlineBuilder for Lines {
    fn move_to(&mut self, x: f32, y: f32) {
        self.close();
        let p = self.transform.apply(x, y);
        self.start = p;
        self.last = p;
    }

    fn line_to(&mut self, x: f32, y: f32) {
        let p = self.transform.apply(x, y);
        self.to(p);
    }

    fn quad_to(&mut self, x1: f32, y1: f32, x: f32, y: f32) {
        let pts = [
            self.last,
            self.transform.apply(x1, y1),
            self.transform.apply(x, y),
        ];
        self.curve(&pts);
    }

    fn curve_to(&mut self, x1: f32, y1: f32, x2: f32, y2: f32, x: f32, y: f32) {
        let pts = [
            self.last,
            self.transform.apply(x1, y1),
            self.transform.apply(x2, y2),
            self.transform.apply(x, y),
        ];
        self.curve(&pts);
    }

    fn close(&mut self) {
        if self.last != self.start {
            self.to(self.start);
        }
    }
}

/// Premultiplied RGBA, 0..=1.
type Rgba = [f32; 4];

fn premultiply(c: RgbaColor) -> Rgba {
    let a = f32::from(c.alpha) / 255.0;
    [
        f32::from(c.red) / 255.0 * a,
        f32::from(c.green) / 255.0 * a,
        f32::from(c.blue) / 255.0 * a,
        a,
    ]
}

/// Paints a COLR glyph into layers of premultiplied RGBA.
struct ColrPainter<'f, 'a> {
    face: &'f Face<'a>,
    width: u32,
    height: u32,
    /// Font units to tile pixels.
    base: Affine,
    transforms: Vec<Transform>,
    outline: Option<Lines>,
    clips: Vec<Vec<f32>>,
    layers: Vec<(Vec<Rgba>, CompositeMode)>,
}

impl<'f, 'a> ColrPainter<'f, 'a> {
    fn new(face: &'f Face<'a>, params: &RasterParams) -> Self {
        let n = (params.width * params.height) as usize;
        Self {
            face,
            width: params.width,
            height: params.height,
            base: Affine(Transform::new(
                params.scale,
                0.0,
                0.0,
                -params.scale,
                params.x,
                params.baseline,
            )),
            transforms: Vec::new(),
            outline: None,
            clips: Vec::new(),
            layers: vec![(vec![[0.0; 4]; n], CompositeMode::SourceOver)],
        }
    }

    /// Font units (under the pushed transforms) to pixels.
    fn current(&self) -> Affine {
        self.transforms
            .iter()
            .fold(self.base, |acc, &t| acc.then(t))
    }

    fn clip(&self) -> Option<&Vec<f32>> {
        self.clips.last()
    }

    fn finish(mut self) -> Vec<u8> {
        while self.layers.len() > 1 {
            self.pop_layer();
        }
        self.layers[0]
            .0
            .iter()
            .flat_map(|p| p.map(|v| (v.clamp(0.0, 1.0) * 255.0 + 0.5) as u8))
            .collect()
    }

    /// The paint's color at pixel `(px, py)` (its center), in the glyph's
    /// space through `inverse`.
    fn color_at(
        paint: &Paint<'_>,
        stops: &[(f32, Rgba)],
        inverse: &Affine,
        px: f32,
        py: f32,
    ) -> Rgba {
        let (x, y) = inverse.apply(px + 0.5, py + 0.5);
        let (t, extend) = match paint {
            Paint::Solid(c) => return premultiply(*c),
            Paint::LinearGradient(g) => {
                let (p0, p1, p2) = ((g.x0, g.y0), (g.x1, g.y1), (g.x2, g.y2));
                // The gradient runs from p0 towards p1, along the
                // perpendicular of p0→p2.
                let d = (p2.0 - p0.0, p2.1 - p0.1);
                let perp = (d.1, -d.0);
                let v = (p1.0 - p0.0, p1.1 - p0.1);
                let pp = perp.0 * perp.0 + perp.1 * perp.1;
                let k = if pp > 0.0 {
                    (v.0 * perp.0 + v.1 * perp.1) / pp
                } else {
                    0.0
                };
                let axis = if pp > 0.0 {
                    (perp.0 * k, perp.1 * k)
                } else {
                    v
                };
                let len = axis.0 * axis.0 + axis.1 * axis.1;
                let t = if len > 0.0 {
                    ((x - p0.0) * axis.0 + (y - p0.1) * axis.1) / len
                } else {
                    0.0
                };
                (t, g.extend)
            }
            Paint::RadialGradient(g) => {
                let (cd, dr) = ((g.x1 - g.x0, g.y1 - g.y0), g.r1 - g.r0);
                let pd = (x - g.x0, y - g.y0);
                let a = cd.0 * cd.0 + cd.1 * cd.1 - dr * dr;
                let b = pd.0 * cd.0 + pd.1 * cd.1 + g.r0 * dr;
                let c = pd.0 * pd.0 + pd.1 * pd.1 - g.r0 * g.r0;
                let t = if a.abs() < 1e-6 {
                    if b.abs() < 1e-6 {
                        0.0
                    } else {
                        c / (2.0 * b)
                    }
                } else {
                    let disc = b * b - a * c;
                    if disc < 0.0 {
                        return [0.0; 4];
                    }
                    let r = disc.sqrt();
                    let (t1, t2) = ((b + r) / a, (b - r) / a);
                    let ok = |t: f32| g.r0 + t * dr >= 0.0;
                    match (ok(t1.max(t2)), ok(t1.min(t2))) {
                        (true, _) => t1.max(t2),
                        (false, true) => t1.min(t2),
                        _ => return [0.0; 4],
                    }
                };
                (t, g.extend)
            }
            Paint::SweepGradient(g) => {
                let t =
                    sweep_position((x - g.center_x, y - g.center_y), g.start_angle, g.end_angle);
                (t, g.extend)
            }
        };
        sample_stops(stops, t, extend)
    }
}

/// Where on its color line a sweep gradient is at `offset` from its center:
/// 0 at `start`, 1 at `end`. The table's angles are in half turns (F2DOT14
/// × 180°, counter-clockwise), as ttf-parser passes them on.
fn sweep_position(offset: (f32, f32), start: f32, end: f32) -> f32 {
    let angle = offset.1.atan2(offset.0).to_degrees().rem_euclid(360.0);
    let (start, end) = (start * 180.0, end * 180.0);
    let span = end - start;
    if span.abs() > 1e-6 {
        (angle - start) / span
    } else {
        0.0
    }
}

/// The color line at `t`.
fn sample_stops(stops: &[(f32, Rgba)], t: f32, extend: GradientExtend) -> Rgba {
    let (Some(first), Some(last)) = (stops.first(), stops.last()) else {
        return [0.0; 4];
    };
    let (lo, hi) = (first.0, last.0);
    let span = hi - lo;
    let t = if span <= 0.0 {
        t
    } else {
        match extend {
            GradientExtend::Pad => t,
            GradientExtend::Repeat => lo + (t - lo).rem_euclid(span),
            GradientExtend::Reflect => {
                let u = (t - lo).rem_euclid(2.0 * span);
                lo + if u > span { 2.0 * span - u } else { u }
            }
        }
    };
    if t <= lo {
        return first.1;
    }
    if t >= hi {
        return last.1;
    }
    let i = stops.partition_point(|s| s.0 <= t).max(1);
    let ((t0, c0), (t1, c1)) = (stops[i - 1], stops[i]);
    let f = if t1 > t0 { (t - t0) / (t1 - t0) } else { 0.0 };
    std::array::from_fn(|k| c0[k] + (c1[k] - c0[k]) * f)
}

fn composite(src: Rgba, dst: Rgba, mode: CompositeMode) -> Rgba {
    let (sa, da) = (src[3], dst[3]);
    let each = |f: &dyn Fn(f32, f32) -> f32| -> Rgba { std::array::from_fn(|k| f(src[k], dst[k])) };
    match mode {
        CompositeMode::Clear => [0.0; 4],
        CompositeMode::Source => src,
        CompositeMode::Destination => dst,
        CompositeMode::DestinationOver => each(&|s, d| d + s * (1.0 - da)),
        CompositeMode::SourceIn => each(&|s, _| s * da),
        CompositeMode::DestinationIn => each(&|_, d| d * sa),
        CompositeMode::SourceOut => each(&|s, _| s * (1.0 - da)),
        CompositeMode::DestinationOut => each(&|_, d| d * (1.0 - sa)),
        CompositeMode::SourceAtop => each(&|s, d| s * da + d * (1.0 - sa)),
        CompositeMode::DestinationAtop => each(&|s, d| d * sa + s * (1.0 - da)),
        CompositeMode::Xor => each(&|s, d| s * (1.0 - da) + d * (1.0 - sa)),
        CompositeMode::Plus => each(&|s, d| (s + d).min(1.0)),
        CompositeMode::Screen => each(&|s, d| s + d - s * d),
        CompositeMode::Multiply => each(&|s, d| s * (1.0 - da) + d * (1.0 - sa) + s * d),
        _ => each(&|s, d| s + d * (1.0 - sa)),
    }
}

impl<'a> Painter<'a> for ColrPainter<'_, 'a> {
    fn outline_glyph(&mut self, glyph_id: GlyphId) {
        // An empty glyph is an empty outline: it covers nothing (not the
        // whole tile, as no outline at all would).
        let mut lines = Lines::new(self.current());
        if self.face.outline_glyph(glyph_id, &mut lines).is_some() {
            lines.close();
        }
        self.outline = Some(lines);
    }

    fn paint(&mut self, paint: Paint<'a>) {
        let (w, h) = (self.width, self.height);
        let mut mask = match self.outline.take() {
            Some(lines) => lines.mask(w, h),
            None => vec![1.0; (w * h) as usize],
        };
        if let Some(clip) = self.clip() {
            for (m, c) in mask.iter_mut().zip(clip) {
                *m *= c;
            }
        }
        let mut stops: Vec<(f32, Rgba)> = match &paint {
            Paint::Solid(_) => Vec::new(),
            Paint::LinearGradient(g) => g
                .stops(0, &[])
                .map(|s| (s.stop_offset, premultiply(s.color)))
                .collect(),
            Paint::RadialGradient(g) => g
                .stops(0, &[])
                .map(|s| (s.stop_offset, premultiply(s.color)))
                .collect(),
            Paint::SweepGradient(g) => g
                .stops(0, &[])
                .map(|s| (s.stop_offset, premultiply(s.color)))
                .collect(),
        };
        stops.sort_by(|a, b| a.0.total_cmp(&b.0));
        let Some(inverse) = self.current().invert() else {
            return;
        };
        let layer = &mut self.layers.last_mut().expect("a base layer").0;
        for (i, (&m, dst)) in mask.iter().zip(layer.iter_mut()).enumerate() {
            if m <= 0.0 {
                continue;
            }
            let (px, py) = ((i as u32 % w) as f32, (i as u32 / w) as f32);
            let c = Self::color_at(&paint, &stops, &inverse, px, py);
            let src: Rgba = c.map(|v| v * m);
            *dst = composite(src, *dst, CompositeMode::SourceOver);
        }
    }

    fn push_clip(&mut self) {
        let (w, h) = (self.width, self.height);
        let mut mask = match self.outline.take() {
            Some(lines) => lines.mask(w, h),
            None => vec![0.0; (w * h) as usize],
        };
        if let Some(clip) = self.clip() {
            for (m, c) in mask.iter_mut().zip(clip) {
                *m *= c;
            }
        }
        self.clips.push(mask);
    }

    fn push_clip_box(&mut self, clipbox: ttf_parser::colr::ClipBox) {
        let mut lines = Lines::new(self.current());
        lines.move_to(clipbox.x_min, clipbox.y_min);
        lines.line_to(clipbox.x_max, clipbox.y_min);
        lines.line_to(clipbox.x_max, clipbox.y_max);
        lines.line_to(clipbox.x_min, clipbox.y_max);
        lines.close();
        let saved = self.outline.replace(lines);
        self.push_clip();
        self.outline = saved;
    }

    fn pop_clip(&mut self) {
        self.clips.pop();
    }

    fn push_layer(&mut self, mode: CompositeMode) {
        let n = (self.width * self.height) as usize;
        self.layers.push((vec![[0.0; 4]; n], mode));
    }

    fn pop_layer(&mut self) {
        if self.layers.len() < 2 {
            return;
        }
        let (top, mode) = self.layers.pop().expect("checked");
        let below = &mut self.layers.last_mut().expect("checked").0;
        for (d, s) in below.iter_mut().zip(top) {
            *d = composite(s, *d, mode);
        }
    }

    fn push_transform(&mut self, transform: Transform) {
        self.transforms.push(transform);
    }

    fn pop_transform(&mut self) {
        self.transforms.pop();
    }
}

/// A color bitmap glyph, scaled (by area) into the tile at its place.
fn bitmap(
    image: &ttf_parser::RasterGlyphImage<'_>,
    params: &RasterParams,
    em_px: f32,
) -> Option<Vec<u8>> {
    let (iw, ih, pixels) = decode(image)?;
    // Strike pixels to tile pixels.
    let s = em_px / f32::from(image.pixels_per_em).max(1.0);
    let left = params.x + f32::from(image.x) * s;
    let top = params.baseline - (f32::from(image.y) + ih as f32) * s;
    Some(resample(
        &pixels,
        iw,
        ih,
        left,
        top,
        s,
        params.width,
        params.height,
    ))
}

/// Premultiplied RGBA pixels of a PNG or BGRA bitmap.
fn decode(image: &ttf_parser::RasterGlyphImage<'_>) -> Option<(u32, u32, Vec<Rgba>)> {
    match image.format {
        RasterImageFormat::PNG => {
            let mut decoder = png::Decoder::new(std::io::Cursor::new(image.data));
            decoder.set_transformations(png::Transformations::normalize_to_color8());
            let mut reader = decoder.read_info().ok()?;
            let mut buf = vec![0; reader.output_buffer_size()?];
            let info = reader.next_frame(&mut buf).ok()?;
            let channels = info.color_type.samples();
            let px = buf[..info.buffer_size()]
                .chunks(channels)
                .map(|p| {
                    let (rgb, a) = match channels {
                        1 => ([p[0]; 3], 255),
                        2 => ([p[0]; 3], p[1]),
                        3 => ([p[0], p[1], p[2]], 255),
                        _ => ([p[0], p[1], p[2]], p[3]),
                    };
                    premultiply(RgbaColor::new(rgb[0], rgb[1], rgb[2], a))
                })
                .collect();
            Some((info.width, info.height, px))
        }
        RasterImageFormat::BitmapPremulBgra32 => {
            let (w, h) = (u32::from(image.width), u32::from(image.height));
            if image.data.len() < (w * h * 4) as usize {
                return None;
            }
            let px = image
                .data
                .chunks(4)
                .take((w * h) as usize)
                .map(|p| [p[2], p[1], p[0], p[3]].map(|v| f32::from(v) / 255.0))
                .collect();
            Some((w, h, px))
        }
        _ => None,
    }
}

/// `pixels` (`iw` × `ih`) drawn `s` times its size with its top-left at
/// `(left, top)`, into a `width` × `height` tile: each tile pixel the
/// average of the image area under it.
#[allow(clippy::too_many_arguments)]
fn resample(
    pixels: &[Rgba],
    iw: u32,
    ih: u32,
    left: f32,
    top: f32,
    s: f32,
    width: u32,
    height: u32,
) -> Vec<u8> {
    let mut out = vec![0u8; (width * height * 4) as usize];
    if s <= 0.0 {
        return out;
    }
    let area = 1.0 / (s * s);
    for ty in 0..height {
        let (y0, y1) = ((ty as f32 - top) / s, (ty as f32 + 1.0 - top) / s);
        if y1 <= 0.0 || y0 >= ih as f32 {
            continue;
        }
        for tx in 0..width {
            let (x0, x1) = ((tx as f32 - left) / s, (tx as f32 + 1.0 - left) / s);
            if x1 <= 0.0 || x0 >= iw as f32 {
                continue;
            }
            let mut acc = [0.0f32; 4];
            for sy in y0.max(0.0).floor() as u32..(y1.ceil() as u32).min(ih) {
                let wy = (y1.min(sy as f32 + 1.0) - y0.max(sy as f32)).max(0.0);
                for sx in x0.max(0.0).floor() as u32..(x1.ceil() as u32).min(iw) {
                    let wx = (x1.min(sx as f32 + 1.0) - x0.max(sx as f32)).max(0.0);
                    let p = pixels[(sy * iw + sx) as usize];
                    for k in 0..4 {
                        acc[k] += p[k] * wx * wy;
                    }
                }
            }
            let o = ((ty * width + tx) * 4) as usize;
            for k in 0..4 {
                out[o + k] = ((acc[k] / area).clamp(0.0, 1.0) * 255.0 + 0.5) as u8;
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resampling_averages_by_area() {
        // A 2×2 opaque red image drawn at half size: one opaque red pixel.
        let red = [1.0, 0.0, 0.0, 1.0];
        let out = resample(&[red; 4], 2, 2, 0.0, 0.0, 0.5, 2, 1);
        assert_eq!(&out[0..4], &[255, 0, 0, 255]);
        assert_eq!(&out[4..8], &[0, 0, 0, 0]);
        // Half a pixel over the left edge: half covered.
        let out = resample(&[red; 4], 2, 2, -0.5, 0.0, 0.5, 1, 1);
        assert_eq!(&out[0..4], &[128, 0, 0, 128]);
    }

    #[test]
    fn gradient_stops() {
        let stops = [(0.0, [0.0, 0.0, 0.0, 1.0]), (1.0, [1.0, 1.0, 1.0, 1.0])];
        let mid = sample_stops(&stops, 0.5, GradientExtend::Pad);
        assert!((mid[0] - 0.5).abs() < 1e-6);
        assert_eq!(sample_stops(&stops, 2.0, GradientExtend::Pad), stops[1].1);
        let r = sample_stops(&stops, 1.25, GradientExtend::Repeat);
        assert!((r[0] - 0.25).abs() < 1e-5);
        let f = sample_stops(&stops, 1.25, GradientExtend::Reflect);
        assert!((f[0] - 0.75).abs() < 1e-5);
    }

    #[test]
    fn sweep_angles_are_half_turns() {
        // A full sweep (0 to 2 half turns): a quarter of the way round is a
        // quarter of the color line, half way round half of it.
        assert!((sweep_position((0.0, 1.0), 0.0, 2.0) - 0.25).abs() < 1e-6);
        assert!((sweep_position((-1.0, 0.0), 0.0, 2.0) - 0.5).abs() < 1e-6);
        // From 90° (half a half turn) to 180°.
        assert!((sweep_position((-1.0, 1.0), 0.5, 1.0) - 0.5).abs() < 1e-5);
    }

    #[test]
    fn porter_duff() {
        let s = [0.5, 0.0, 0.0, 0.5];
        let d = [0.0, 0.0, 1.0, 1.0];
        assert_eq!(
            composite(s, d, CompositeMode::SourceOver),
            [0.5, 0.0, 0.5, 1.0]
        );
        assert_eq!(
            composite(s, d, CompositeMode::DestinationIn),
            [0.0, 0.0, 0.5, 0.5]
        );
        assert_eq!(composite(s, d, CompositeMode::Clear), [0.0; 4]);
    }

    #[test]
    fn affine_inverse() {
        let t = Affine(Transform::new(2.0, 0.5, -1.0, 3.0, 4.0, -2.0));
        let inv = t.invert().unwrap();
        let (x, y) = t.apply(1.5, -0.25);
        let (bx, by) = inv.apply(x, y);
        assert!((bx - 1.5).abs() < 1e-5 && (by + 0.25).abs() < 1e-5);
    }
}
