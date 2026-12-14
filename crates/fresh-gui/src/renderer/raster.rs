//! Glyph outlines to coverage bitmaps, with no GPU.
//!
//! A glyph is drawn into a tile (its slot's columns and a cell either side,
//! by the row's height), at the origin the layout gave it, and clipped to
//! the tile. Coverage is the exact area of each pixel the outline covers (a
//! signed-area accumulation rasterizer, as in `font-rs`), nonzero winding.
//!
//! Bold without a bold font is the outline drawn twice, the second time
//! moved right ([`bold_offset`]); italic without an italic font is the
//! outline slanted a quarter (its top to the right of its baseline).

use rustybuzz::ttf_parser::{GlyphId, OutlineBuilder};
use rustybuzz::Face;

/// How a glyph is drawn into its tile.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct RasterParams {
    /// The tile's size in pixels.
    pub width: u32,
    pub height: u32,
    /// The glyph's origin in the tile: from its left edge, and the baseline
    /// from its top.
    pub x: f32,
    pub baseline: f32,
    /// Pixels per font unit.
    pub scale: f32,
    pub fake_bold: bool,
    pub fake_italic: bool,
}

/// How far right the second stroke of a faked bold goes: 1/32 of the row
/// (0.75 px in a 24 px row).
pub(crate) fn bold_offset(row_height: u32) -> f32 {
    row_height as f32 / 32.0
}

/// The slant of a faked italic: x moves this much right per pixel up.
const ITALIC_SLANT: f32 = 0.25;

/// The glyph's coverage, one byte a pixel, rows top to bottom; `None` when
/// it covers nothing (a space).
pub(crate) fn rasterize(face: &Face<'_>, glyph: u16, params: &RasterParams) -> Option<Vec<u8>> {
    let mut canvas = Canvas::new(params.width, params.height);
    let mut strokes = vec![0.0];
    if params.fake_bold {
        strokes.push(bold_offset(params.height));
    }
    for dx in strokes {
        let mut pen = Pen {
            canvas: &mut canvas,
            params,
            dx,
            start: (0.0, 0.0),
            last: (0.0, 0.0),
        };
        face.outline_glyph(GlyphId(glyph), &mut pen)?;
        pen.close();
    }
    let coverage = canvas.coverage();
    coverage.iter().any(|&c| c != 0).then_some(coverage)
}

/// Font units to tile pixels, as `params` say.
fn transform(params: &RasterParams, dx: f32, x: f32, y: f32) -> (f32, f32) {
    let up = y * params.scale;
    let mut px = params.x + dx + x * params.scale;
    if params.fake_italic {
        // Slanted about the row's middle, so the glyph stays centered (the
        // tile's overhang gives the slant room).
        let above_middle = up - (params.baseline - params.height as f32 / 2.0);
        px += ITALIC_SLANT * above_middle;
    }
    (px, params.baseline - up)
}

/// Builds the outline into the canvas: curves flattened into lines.
struct Pen<'c, 'p> {
    canvas: &'c mut Canvas,
    params: &'p RasterParams,
    dx: f32,
    start: (f32, f32),
    last: (f32, f32),
}

impl Pen<'_, '_> {
    fn point(&self, x: f32, y: f32) -> (f32, f32) {
        transform(self.params, self.dx, x, y)
    }

    fn line(&mut self, to: (f32, f32)) {
        self.canvas.line(self.last, to);
        self.last = to;
    }
}

/// How many lines a curve with these control points becomes: one per two
/// pixels of its control polygon, at least one.
fn segments(points: &[(f32, f32)]) -> usize {
    let length: f32 = points
        .windows(2)
        .map(|w| (w[1].0 - w[0].0).hypot(w[1].1 - w[0].1))
        .sum();
    ((length / 2.0).ceil() as usize).clamp(1, 64)
}

impl OutlineBuilder for Pen<'_, '_> {
    fn move_to(&mut self, x: f32, y: f32) {
        self.close();
        let p = self.point(x, y);
        self.start = p;
        self.last = p;
    }

    fn line_to(&mut self, x: f32, y: f32) {
        let p = self.point(x, y);
        self.line(p);
    }

    fn quad_to(&mut self, x1: f32, y1: f32, x: f32, y: f32) {
        let (p0, p1, p2) = (self.last, self.point(x1, y1), self.point(x, y));
        let n = segments(&[p0, p1, p2]);
        for i in 1..=n {
            let t = i as f32 / n as f32;
            let u = 1.0 - t;
            self.line((
                u * u * p0.0 + 2.0 * u * t * p1.0 + t * t * p2.0,
                u * u * p0.1 + 2.0 * u * t * p1.1 + t * t * p2.1,
            ));
        }
    }

    fn curve_to(&mut self, x1: f32, y1: f32, x2: f32, y2: f32, x: f32, y: f32) {
        let (p0, p1, p2, p3) = (
            self.last,
            self.point(x1, y1),
            self.point(x2, y2),
            self.point(x, y),
        );
        let n = segments(&[p0, p1, p2, p3]);
        for i in 1..=n {
            let t = i as f32 / n as f32;
            let u = 1.0 - t;
            let (a, b, c, d) = (u * u * u, 3.0 * u * u * t, 3.0 * u * t * t, t * t * t);
            self.line((
                a * p0.0 + b * p1.0 + c * p2.0 + d * p3.0,
                a * p0.1 + b * p1.1 + c * p2.1 + d * p3.1,
            ));
        }
    }

    fn close(&mut self) {
        if self.last != self.start {
            self.line(self.start);
        }
    }
}

/// Signed area accumulation: each line adds, to the pixels it crosses, the
/// area to their right it bounds; a running sum along a row is then each
/// pixel's coverage.
pub(crate) struct Canvas {
    width: usize,
    height: usize,
    /// `width + 2` a row: a line on the right edge writes one or two past it.
    acc: Vec<f32>,
}

impl Canvas {
    pub fn new(width: u32, height: u32) -> Self {
        let (width, height) = (width as usize, height as usize);
        Self {
            width,
            height,
            acc: vec![0.0; (width + 2) * height],
        }
    }

    /// Add the line from `a` to `b` (pixels, y down), clipped to the tile:
    /// the parts left or right of it run along its edge instead, which keeps
    /// the area inside the same.
    pub fn line(&mut self, a: (f32, f32), b: (f32, f32)) {
        let w = self.width as f32;
        // Split where the line crosses x = 0 and x = w.
        let mut cuts = [0.0f32, 1.0, 1.0, 1.0];
        let mut n = 1;
        for edge in [0.0, w] {
            if (a.0 - edge) * (b.0 - edge) < 0.0 {
                cuts[n] = (edge - a.0) / (b.0 - a.0);
                n += 1;
            }
        }
        cuts[n] = 1.0;
        cuts[1..n].sort_by(f32::total_cmp);
        let at = |t: f32| (a.0 + (b.0 - a.0) * t, a.1 + (b.1 - a.1) * t);
        for i in 0..n {
            let (p, q) = (at(cuts[i]), at(cuts[i + 1]));
            let clamp = |p: (f32, f32)| (p.0.clamp(0.0, w), p.1);
            self.clipped_line(clamp(p), clamp(q));
        }
    }

    /// `font-rs`'s line accumulation, for a line within 0..=width.
    fn clipped_line(&mut self, p0: (f32, f32), p1: (f32, f32)) {
        if (p0.1 - p1.1).abs() <= f32::EPSILON {
            return;
        }
        let (dir, p0, p1) = if p0.1 < p1.1 {
            (1.0, p0, p1)
        } else {
            (-1.0, p1, p0)
        };
        let stride = self.width + 2;
        let w = self.width as f32;
        let dxdy = (p1.0 - p0.0) / (p1.1 - p0.1);
        let mut x = p0.0;
        if p0.1 < 0.0 {
            x -= p0.1 * dxdy;
        }
        let y_start = p0.1.max(0.0) as usize;
        let y_end = self.height.min(p1.1.ceil().max(0.0) as usize);
        for y in y_start..y_end {
            let row = y * stride;
            let dy = ((y + 1) as f32).min(p1.1) - (y as f32).max(p0.1);
            let xnext = x + dxdy * dy;
            let d = dy * dir;
            let (x0, x1) = if x < xnext { (x, xnext) } else { (xnext, x) };
            // (Rounding can take them a hair outside the tile.)
            let (x0, x1) = (x0.clamp(0.0, w), x1.clamp(0.0, w));
            let x0floor = x0.floor();
            let x0i = x0floor as usize;
            let x1ceil = x1.ceil();
            let x1i = x1ceil as usize;
            if x1i <= x0i + 1 {
                let xmf = 0.5 * (x0 + x1) - x0floor;
                self.acc[row + x0i] += d - d * xmf;
                self.acc[row + x0i + 1] += d * xmf;
            } else {
                let s = (x1 - x0).recip();
                let x0f = x0 - x0floor;
                let a0 = 0.5 * s * (1.0 - x0f) * (1.0 - x0f);
                let x1f = x1 - x1ceil + 1.0;
                let am = 0.5 * s * x1f * x1f;
                self.acc[row + x0i] += d * a0;
                if x1i == x0i + 2 {
                    self.acc[row + x0i + 1] += d * (1.0 - a0 - am);
                } else {
                    let a1 = s * (1.5 - x0f);
                    self.acc[row + x0i + 1] += d * (a1 - a0);
                    for xi in x0i + 2..x1i - 1 {
                        self.acc[row + xi] += d * s;
                    }
                    let a2 = a1 + (x1i - x0i - 3) as f32 * s;
                    self.acc[row + x1i - 1] += d * (1.0 - a2 - am);
                }
                self.acc[row + x1i] += d * am;
            }
            x = xnext;
        }
    }

    /// Each pixel's coverage, 0..=255.
    pub fn coverage(&self) -> Vec<u8> {
        let stride = self.width + 2;
        let mut out = Vec::with_capacity(self.width * self.height);
        for row in self.acc.chunks(stride).take(self.height) {
            let mut sum = 0.0f32;
            for &a in &row[..self.width] {
                sum += a;
                out.push((sum.abs().min(1.0) * 255.0 + 0.5) as u8);
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::renderer::font::tests::MAIN;
    use crate::renderer::font::Font;

    fn square(canvas: &mut Canvas, x0: f32, y0: f32, x1: f32, y1: f32) {
        canvas.line((x0, y0), (x1, y0));
        canvas.line((x1, y0), (x1, y1));
        canvas.line((x1, y1), (x0, y1));
        canvas.line((x0, y1), (x0, y0));
    }

    #[test]
    fn exact_area_coverage() {
        let mut canvas = Canvas::new(4, 3);
        square(&mut canvas, 1.0, 0.0, 2.5, 2.0);
        let c = canvas.coverage();
        assert_eq!(&c[0..4], &[0, 255, 128, 0]);
        assert_eq!(&c[4..8], &[0, 255, 128, 0]);
        assert_eq!(&c[8..12], &[0, 0, 0, 0]);
    }

    #[test]
    fn clipped_to_the_tile() {
        // A square hanging over every edge: what is inside is full.
        let mut canvas = Canvas::new(3, 3);
        square(&mut canvas, -2.0, -2.0, 5.0, 5.0);
        assert!(canvas.coverage().iter().all(|&c| c == 255));
        // Entirely to the left or right: nothing.
        let mut canvas = Canvas::new(3, 3);
        square(&mut canvas, -5.0, 0.0, -1.0, 3.0);
        square(&mut canvas, 4.0, 0.0, 9.0, 3.0);
        assert!(canvas.coverage().iter().all(|&c| c == 0));
        // A diagonal crossing the left edge keeps its area inside.
        let mut canvas = Canvas::new(2, 2);
        canvas.line((-2.0, 0.0), (2.0, 2.0));
        canvas.line((2.0, 2.0), (2.0, 0.0));
        canvas.line((2.0, 0.0), (-2.0, 0.0));
        let c = canvas.coverage();
        let area: u32 = c.iter().map(|&v| u32::from(v)).sum();
        // Inside x 0..2, under y = (x + 2) / 2: 3 px².
        assert!((area as f32 / 255.0 - 3.0).abs() < 0.03, "{c:?}");
    }

    fn params(fake_bold: bool, fake_italic: bool) -> RasterParams {
        let font = Font::new(MAIN).unwrap();
        RasterParams {
            width: 11,
            height: 24,
            x: 0.0,
            baseline: font.baseline(24),
            scale: font.scale(24),
            fake_bold,
            fake_italic,
        }
    }

    fn draw(ch: char, p: &RasterParams) -> Option<Vec<u8>> {
        let font = Font::new(MAIN).unwrap();
        let glyph = font.face().glyph_index(ch).unwrap().0;
        rasterize(font.face(), glyph, p)
    }

    fn ink(c: &[u8]) -> u32 {
        c.iter().map(|&v| u32::from(v)).sum()
    }

    #[test]
    fn a_space_is_blank_and_a_letter_is_not() {
        assert_eq!(draw(' ', &params(false, false)), None);
        let l = draw('l', &params(false, false)).unwrap();
        assert_eq!(l.len(), 11 * 24);
        assert!(ink(&l) > 255 * 15);
    }

    #[test]
    fn full_block_fills_the_cell() {
        // U+2588 is as wide as the advance and as tall as the line.
        let c = draw('\u{2588}', &params(false, false)).unwrap();
        let full = c.iter().filter(|&&v| v == 255).count();
        assert!(full >= 11 * 22, "{full}");
    }

    #[test]
    fn fake_bold_adds_ink() {
        let regular = ink(&draw('l', &params(false, false)).unwrap());
        let bold = ink(&draw('l', &params(true, false)).unwrap());
        assert!(bold > regular + regular / 5, "{regular} -> {bold}");
    }

    #[test]
    fn fake_italic_leans_right() {
        let centroid = |c: &[u8], rows: std::ops::Range<usize>| {
            let (mut sum, mut total) = (0.0, 0.0);
            for y in rows {
                for x in 0..11 {
                    let v = f32::from(c[y * 11 + x]);
                    sum += v * x as f32;
                    total += v;
                }
            }
            sum / total
        };
        let c = draw('|', &params(false, true)).unwrap();
        // The top of the bar against its bottom.
        assert!(centroid(&c, 3..8) > centroid(&c, 13..18) + 1.5);
    }

    #[test]
    fn fake_italic_stays_centered() {
        // Slanted about the row's middle: the ink's center moves less than a
        // pixel, whatever the tile's width.
        let center = |c: &[u8], width: usize| {
            let (mut sum, mut total) = (0.0, 0.0);
            for (i, &v) in c.iter().enumerate() {
                sum += f32::from(v) * (i % width) as f32;
                total += f32::from(v);
            }
            sum / total
        };
        for width in [11u32, 33, 44] {
            let mut p = params(false, false);
            p.width = width;
            p.x = (width as f32 - 11.0) / 2.0;
            let upright = center(&draw('l', &p).unwrap(), width as usize);
            p.fake_italic = true;
            let italic = center(&draw('l', &p).unwrap(), width as usize);
            assert!(
                (italic - upright).abs() < 1.0,
                "{width}: {upright} -> {italic}"
            );
        }
    }
}
