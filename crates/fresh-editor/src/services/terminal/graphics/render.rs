//! Drawing a terminal program's images without the outer terminal's help:
//! decoding them, fitting a placement's part to its cells, and encoding the
//! result as half-block cells or sixel.
//!
//! An outer kitty terminal gets the program's original data and does all of
//! this itself; see `app::terminal_images`.

#[cfg(test)]
use super::image::Fit as Sizing;
use super::image::{ImageData, ImageDraw, RenditionKey, Rgba};
use std::sync::Arc;

/// Largest image (in pixels) decoded; bigger ones are not drawn. 16 M
/// pixels is 64 MiB of RGBA, held while the image lives.
pub(crate) const MAX_DECODED_PIXELS: u64 = 16 << 20;
/// Renditions kept per image.
const MAX_RENDITIONS: usize = 6;

/// An image's pixels as RGBA.
pub fn decode(image: &ImageData) -> Option<Rgba> {
    if u64::from(image.width) * u64::from(image.height) > MAX_DECODED_PIXELS {
        return None;
    }
    let bytes: &[u8] = &image.bytes;
    let (w, h) = (image.width, image.height);
    let n = w as usize * h as usize;
    let pixels = match image.format {
        24 => {
            let rgb = bytes.get(..n * 3)?;
            let mut out = Vec::with_capacity(n * 4);
            for px in rgb.chunks_exact(3) {
                out.extend_from_slice(&[px[0], px[1], px[2], 255]);
            }
            out
        }
        32 => bytes.get(..n * 4)?.to_vec(),
        // A panic in the decoder is no picture, not the end of the editor.
        100 => {
            return crate::services::contained_panic::contain(|| decode_png(bytes))
                .ok()
                .flatten()
        }
        _ => return None,
    };
    Some(Rgba {
        width: w,
        height: h,
        pixels,
    })
}

/// `image` made no larger than `max_width` × `max_height`, keeping its
/// aspect, each pixel the average of the ones it covers (weighted by
/// alpha, so a transparent pixel lends no color); `None` when it is that
/// small already. Work in proportion to `image`'s pixels.
pub(crate) fn shrink(image: &Rgba, max_width: u32, max_height: u32) -> Option<Rgba> {
    let (w, h) = (u64::from(image.width), u64::from(image.height));
    let (mw, mh) = (u64::from(max_width.max(1)), u64::from(max_height.max(1)));
    if w <= mw && h <= mh {
        return None;
    }
    // The side that binds sets the scale; the other follows, rounded up.
    let (nw, nh) = if w * mh >= h * mw {
        (mw, (h * mw).div_ceil(w).max(1))
    } else {
        ((w * mh).div_ceil(h).max(1), mh)
    };
    let (w, h, nw, nh) = (w as usize, h as usize, nw as usize, nh as usize);
    if image.pixels.len() < w * h * 4 {
        return None;
    }
    // Source column x and row y fall in target column x * nw / w and row
    // y * nh / h: each target pixel averages a block of whole source pixels.
    let column: Vec<usize> = (0..w).map(|x| x * nw / w).collect();
    let mut out = vec![0u8; nw * nh * 4];
    // Per target column of the current target row: alpha-weighted red,
    // green and blue, alpha, and how many source pixels.
    let mut sums = vec![[0u64; 5]; nw];
    let mut y = 0;
    for ty in 0..nh {
        sums.iter_mut().for_each(|s| *s = [0; 5]);
        while y < h && y * nh / h == ty {
            let row = &image.pixels[y * w * 4..(y + 1) * w * 4];
            for (x, px) in row.chunks_exact(4).enumerate() {
                let s = &mut sums[column[x]];
                let a = u64::from(px[3]);
                s[0] += u64::from(px[0]) * a;
                s[1] += u64::from(px[1]) * a;
                s[2] += u64::from(px[2]) * a;
                s[3] += a;
                s[4] += 1;
            }
            y += 1;
        }
        for (tx, s) in sums.iter().enumerate() {
            let o = &mut out[(ty * nw + tx) * 4..][..4];
            // Rounded to nearest; nothing to divide (no alpha, no pixels)
            // leaves zero.
            let avg = |sum: u64, n: u64| (sum + n / 2).checked_div(n).unwrap_or(0) as u8;
            for c in 0..3 {
                o[c] = avg(s[c], s[3]);
            }
            o[3] = avg(s[3], s[4]);
        }
    }
    Some(Rgba {
        width: nw as u32,
        height: nh as u32,
        pixels: out,
    })
}

fn decode_png(bytes: &[u8]) -> Option<Rgba> {
    let mut decoder = png::Decoder::new_with_limits(
        std::io::Cursor::new(bytes),
        png::Limits {
            bytes: (MAX_DECODED_PIXELS * 4) as usize,
        },
    );
    decoder.set_transformations(png::Transformations::normalize_to_color8());
    let mut reader = decoder.read_info().ok()?;
    let mut buf = vec![0; reader.output_buffer_size()?];
    let info = reader.next_frame(&mut buf).ok()?;
    let (w, h) = (info.width, info.height);
    let n = w as usize * h as usize;
    let data = &buf[..info.buffer_size()];
    let mut out = Vec::with_capacity(n * 4);
    match info.color_type {
        png::ColorType::Rgba => out.extend_from_slice(data.get(..n * 4)?),
        png::ColorType::Rgb => {
            for px in data.get(..n * 3)?.chunks_exact(3) {
                out.extend_from_slice(&[px[0], px[1], px[2], 255]);
            }
        }
        png::ColorType::GrayscaleAlpha => {
            for px in data.get(..n * 2)?.chunks_exact(2) {
                out.extend_from_slice(&[px[0], px[0], px[0], px[1]]);
            }
        }
        png::ColorType::Grayscale => {
            for &g in data.get(..n)? {
                out.extend_from_slice(&[g, g, g, 255]);
            }
        }
        // Expanded by `normalize_to_color8`.
        png::ColorType::Indexed => return None,
    }
    Some(Rgba {
        width: w,
        height: h,
        pixels: out,
    })
}

/// How much a half block's opacity is boosted over its pixels' average (see
/// [`Fit::sample`]).
const STROKE_BOOST: u64 = 4;

/// Maps device pixels of a placement (relative to its top-left cell) to the
/// image, sized as kitty sizes it ([`ImageDraw::scale`]) — the same mapping
/// as [`ImageDraw::part_source`].
struct Fit {
    src: [u32; 4],
    scale: (f64, f64),
    offset: (f64, f64),
}

impl Fit {
    fn new(draw: &ImageDraw, cell: (u16, u16)) -> Option<Self> {
        let [_, _, sw, sh] = draw.src;
        if sw == 0 || sh == 0 {
            return None;
        }
        let scale = draw.scale(cell);
        (scale.0 > 0.0 && scale.1 > 0.0).then_some(Self {
            src: draw.src,
            scale,
            offset: draw.origin(cell),
        })
    }

    /// The average color of the device-pixel box `[x0, x1) × [y0, y1)`,
    /// alpha-weighted; transparent where it falls beside the image.
    ///
    /// Its opacity is the box's average, or with `strokes` that boosted
    /// fourfold, up to its most opaque pixel's. A box much larger than a
    /// pixel (a half block's) then shows a thin line drawn over transparency
    /// in nearly its own color, where the average fades it into what is under
    /// the picture until a pen stroke of a plot all but vanishes; and a box
    /// the line only grazes stays faint, so the line keeps its course rather
    /// than thickening to every box it touches. A box opaque throughout comes
    /// out the same either way.
    fn sample(&self, img: &Rgba, x0: f64, y0: f64, x1: f64, y1: f64, strokes: bool) -> [u8; 4] {
        let [sx, sy, sw, sh] = self.src;
        let to_x = |d: f64| (d - self.offset.0) / self.scale.0;
        let to_y = |d: f64| (d - self.offset.1) / self.scale.1;
        let (ax, ay) = (to_x(x0).max(0.0), to_y(y0).max(0.0));
        let (bx, by) = (to_x(x1).min(f64::from(sw)), to_y(y1).min(f64::from(sh)));
        if ax >= f64::from(sw) || ay >= f64::from(sh) || bx <= ax || by <= ay {
            return [0, 0, 0, 0];
        }
        let lx = (ax.floor() as u32).min(sw - 1);
        let ly = (ay.floor() as u32).min(sh - 1);
        let hx = (bx.ceil() as u32).clamp(lx + 1, sw);
        let hy = (by.ceil() as u32).clamp(ly + 1, sh);
        // Big boxes are sampled on a grid rather than read in full.
        let step_x = ((hx - lx) / 16).max(1);
        let step_y = ((hy - ly) / 16).max(1);
        let (mut r, mut g, mut b, mut a, mut count) = (0u64, 0u64, 0u64, 0u64, 0u64);
        let mut most = 0u64;
        let mut y = ly;
        while y < hy {
            let mut x = lx;
            while x < hx {
                let px = sx + x;
                let py = sy + y;
                if px < img.width && py < img.height {
                    let i = (py as usize * img.width as usize + px as usize) * 4;
                    let p = &img.pixels[i..i + 4];
                    let pa = u64::from(p[3]);
                    r += u64::from(p[0]) * pa;
                    g += u64::from(p[1]) * pa;
                    b += u64::from(p[2]) * pa;
                    a += pa;
                    most = most.max(pa);
                }
                count += 1;
                x += step_x;
            }
            y += step_y;
        }
        // Covered fraction of the box (the part beside the image is clear).
        let covered =
            ((bx - ax) * (by - ay) / ((to_x(x1) - to_x(x0)) * (to_y(y1) - to_y(y0)))).min(1.0);
        if a == 0 || count == 0 {
            return [0, 0, 0, 0];
        }
        [
            (r / a) as u8,
            (g / a) as u8,
            (b / a) as u8,
            (if strokes {
                (a / count * STROKE_BOOST).min(most)
            } else {
                a / count
            } as f64
                * covered)
                .round() as u8,
        ]
    }
}

fn cached(
    image: &ImageData,
    key: RenditionKey,
    make: impl FnOnce() -> Option<Vec<u8>>,
) -> Option<Arc<Vec<u8>>> {
    if let Ok(cache) = image.renditions.lock() {
        if let Some((_, v)) = cache.iter().find(|(k, _)| *k == key) {
            return Some(v.clone());
        }
    }
    let made = Arc::new(make()?);
    if let Ok(mut cache) = image.renditions.lock() {
        if cache.len() >= MAX_RENDITIONS {
            cache.remove(0);
        }
        cache.push((key, made.clone()));
    }
    Some(made)
}

fn key(kind: u8, draw: &ImageDraw, cell: (u16, u16)) -> RenditionKey {
    RenditionKey {
        kind,
        grid: draw.grid,
        src: draw.src,
        part: draw.part,
        cell,
        laid_out_cell: draw.laid_out_cell,
    }
}

/// The part's cells as half blocks: for each cell (row by row), the RGBA of
/// its upper and lower half, 8 bytes.
pub fn half_blocks(draw: &ImageDraw, cell: (u16, u16)) -> Option<Arc<Vec<u8>>> {
    cached(&draw.image, key(1, draw, cell), || {
        let img = draw.image.decoded()?;
        let fit = Fit::new(draw, cell)?;
        let [c0, r0, cols, rows] = draw.part.map(f64::from);
        let (cw, ch) = (f64::from(cell.0), f64::from(cell.1));
        let mut out = Vec::with_capacity(cols as usize * rows as usize * 8);
        for r in 0..rows as u32 {
            for c in 0..cols as u32 {
                let x0 = (c0 + f64::from(c)) * cw;
                let y0 = (r0 + f64::from(r)) * ch;
                out.extend(fit.sample(&img, x0, y0, x0 + cw, y0 + ch / 2.0, true));
                out.extend(fit.sample(&img, x0, y0 + ch / 2.0, x0 + cw, y0 + ch, true));
            }
        }
        Some(out)
    })
}

/// The part as a sixel image of `cell`-sized cells. Sixel is drawn in bands
/// of six pixel rows, so the last band may reach into the row below; the
/// rows past the part are left transparent, so nothing is drawn there.
pub fn sixel(draw: &ImageDraw, cell: (u16, u16)) -> Option<Arc<Vec<u8>>> {
    cached(&draw.image, key(2, draw, cell), || {
        let img = draw.image.decoded()?;
        let fit = Fit::new(draw, cell)?;
        let [c0, r0, cols, rows] = draw.part.map(u32::from);
        let (cw, ch) = (u32::from(cell.0), u32::from(cell.1));
        let width = cols * cw;
        let full = rows * ch;
        let height = full.div_ceil(6) * 6;
        if width == 0 || height == 0 {
            return None;
        }
        let (ox, oy) = (f64::from(c0 * cw), f64::from(r0 * ch));
        let mut sampled = vec![None; width as usize * full as usize];
        for y in 0..full {
            for x in 0..width {
                let (fx, fy) = (ox + f64::from(x), oy + f64::from(y));
                let p = fit.sample(&img, fx, fy, fx + 1.0, fy + 1.0, false);
                if p[3] >= 128 {
                    sampled[(y * width + x) as usize] = Some([p[0], p[1], p[2]]);
                }
            }
        }
        let exact = flat_colors(&sampled);
        // Palette index per pixel, `None` for transparent.
        let mut index = vec![None; width as usize * height as usize];
        for y in 0..full {
            for x in 0..width {
                let i = (y * width + x) as usize;
                index[i] = sampled[i].map(|c| match exact.iter().position(|e| *e == c) {
                    Some(n) => EXACT_BASE + n as u8,
                    None => quantize([c[0], c[1], c[2], 255], x, y),
                });
            }
        }
        Some(encode_sixel(width, height, &index, &exact))
    })
}

/// The part as RGBA pixels of `cell`-sized cells (its columns times the
/// cell width across, its rows times the cell height down), transparent
/// beside the image: for a client that shows pictures itself (the web
/// client, through the workspace server).
pub fn pixels(draw: &ImageDraw, cell: (u16, u16)) -> Option<Arc<Vec<u8>>> {
    cached(&draw.image, key(3, draw, cell), || {
        let img = draw.image.decoded()?;
        let fit = Fit::new(draw, cell)?;
        let [c0, r0, cols, rows] = draw.part.map(u32::from);
        let (cw, ch) = (u32::from(cell.0), u32::from(cell.1));
        let (width, height) = (cols * cw, rows * ch);
        if width == 0 || height == 0 {
            return None;
        }
        let (ox, oy) = (f64::from(c0 * cw), f64::from(r0 * ch));
        let mut out = Vec::with_capacity(width as usize * height as usize * 4);
        for y in 0..height {
            for x in 0..width {
                let (fx, fy) = (ox + f64::from(x), oy + f64::from(y));
                out.extend(fit.sample(&img, fx, fy, fx + 1.0, fy + 1.0, false));
            }
        }
        Some(out)
    })
}

/// The first of the registers past the 6×7×6 cube, which hold the
/// picture's own [`flat_colors`].
const EXACT_BASE: u8 = 252;

/// **The colors a picture is flat in**, each given a register of its own:
/// the most common ones the cube has no entry for, up to the four registers
/// past it, each covering at least a hundredth of the picture.
///
/// The cube can only dither a color between its entries, and on a flat
/// area that is a checkerboard: a dark theme's page (`#1e1e1e` lies between
/// two of the cube's greys) was drawn as a two-color mesh. A page is mostly
/// a few such colors — its ground, a code block's, a table's stripe — so
/// these are drawn exactly, and only what is left (pictures, gradients,
/// anti-aliased edges) is dithered.
fn flat_colors(pixels: &[Option<[u8; 3]>]) -> Vec<[u8; 3]> {
    let mut counts: std::collections::HashMap<[u8; 3], usize> = std::collections::HashMap::new();
    for c in pixels.iter().flatten() {
        *counts.entry(*c).or_default() += 1;
    }
    let least = (pixels.len() / 100).max(1);
    let mut common: Vec<([u8; 3], usize)> = counts
        .into_iter()
        .filter(|(c, n)| *n >= least && !in_cube(*c))
        .collect();
    // Most common first; ties by color, so the palette doesn't depend on a
    // hash map's order.
    common.sort_by(|a, b| b.1.cmp(&a.1).then(a.0.cmp(&b.0)));
    common.into_iter().take(4).map(|(c, _)| c).collect()
}

/// Whether the cube has an entry of exactly this color.
fn in_cube(c: [u8; 3]) -> bool {
    let on = |v: u8, steps: u32| {
        let level = (u32::from(v) * (steps - 1) + 127) / 255;
        level * 255 / (steps - 1) == u32::from(v) && (level * 255).is_multiple_of(steps - 1)
    };
    on(c[0], 6) && on(c[1], 7) && on(c[2], 6)
}

/// A color to the 6×7×6 palette (252 registers), with a little ordered
/// dither so gradients don't band.
fn quantize(p: [u8; 4], x: u32, y: u32) -> u8 {
    const BAYER: [[i32; 4]; 4] = [[0, 8, 2, 10], [12, 4, 14, 6], [3, 11, 1, 9], [15, 7, 13, 5]];
    let d = BAYER[(y % 4) as usize][(x % 4) as usize] - 8;
    let level = |v: u8, steps: i32| -> i32 {
        let v = i32::from(v) + d * 255 / (steps * 16);
        ((v.clamp(0, 255) * (steps - 1) + 127) / 255).clamp(0, steps - 1)
    };
    (level(p[0], 6) * 42 + level(p[1], 7) * 6 + level(p[2], 6)) as u8
}

fn palette_rgb(i: u8) -> (u32, u32, u32) {
    let i = u32::from(i);
    let (r, g, b) = (i / 42, (i / 6) % 7, i % 6);
    (r * 100 / 5, g * 100 / 6, b * 100 / 5)
}

/// Sixel data for a `width` × `height` (a multiple of 6) image of palette
/// indices, transparent where `None`: the cube's, and from [`EXACT_BASE`]
/// on, the `exact` colors.
fn encode_sixel(width: u32, height: u32, index: &[Option<u8>], exact: &[[u8; 3]]) -> Vec<u8> {
    let mut out = Vec::new();
    // P2 = 1: pixels not drawn keep what's beneath.
    out.extend_from_slice(format!("\x1bP0;1;0q\"1;1;{width};{height}").as_bytes());
    let mut used = [false; 256];
    for &i in index.iter().flatten() {
        used[i as usize] = true;
    }
    for (i, _) in used.iter().enumerate().filter(|(_, u)| **u) {
        let (r, g, b) = match (i as u8).checked_sub(EXACT_BASE) {
            // Sixel colors are percentages: the nearest one.
            Some(n) => {
                let pct = |v: u8| (u32::from(v) * 100 + 127) / 255;
                let c = exact[n as usize];
                (pct(c[0]), pct(c[1]), pct(c[2]))
            }
            None => palette_rgb(i as u8),
        };
        out.extend_from_slice(format!("#{i};2;{r};{g};{b}").as_bytes());
    }
    let w = width as usize;
    for band in 0..(height / 6) as usize {
        let mut colors: Vec<u8> = Vec::new();
        let mut bits: std::collections::HashMap<u8, Vec<u8>> = std::collections::HashMap::new();
        for dy in 0..6 {
            let row = (band * 6 + dy) * w;
            for x in 0..w {
                if let Some(c) = index[row + x] {
                    let line = bits.entry(c).or_insert_with(|| {
                        colors.push(c);
                        vec![0; w]
                    });
                    line[x] |= 1 << dy;
                }
            }
        }
        for (n, c) in colors.iter().enumerate() {
            if n > 0 {
                out.push(b'$');
            }
            out.extend_from_slice(format!("#{c}").as_bytes());
            let line = &bits[c];
            let mut x = 0;
            while x < w {
                let v = line[x];
                let mut run = 1;
                while x + run < w && line[x + run] == v {
                    run += 1;
                }
                let ch = 63 + v;
                if run > 3 {
                    out.extend_from_slice(format!("!{run}").as_bytes());
                    out.push(ch);
                } else {
                    out.extend(std::iter::repeat_n(ch, run));
                }
                x += run;
            }
        }
        out.push(b'-');
    }
    out.extend_from_slice(b"\x1b\\");
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rgba(w: u32, h: u32, px: [u8; 4]) -> Rgba {
        Rgba {
            width: w,
            height: h,
            pixels: px.repeat((w * h) as usize),
        }
    }

    #[test]
    fn shrink_keeps_the_aspect_and_leaves_a_small_image_alone() {
        let small = shrink(&rgba(4000, 3000, [7, 8, 9, 255]), 1000, 1000).unwrap();
        assert_eq!((small.width, small.height), (1000, 750));
        assert_eq!(small.pixels.len(), 1000 * 750 * 4);
        assert_eq!(&small.pixels[..4], &[7, 8, 9, 255]);
        let tall = shrink(&rgba(300, 3000, [0; 4]), 1000, 600).unwrap();
        assert_eq!((tall.width, tall.height), (60, 600));
        assert!(shrink(&rgba(20, 10, [0; 4]), 1000, 1000).is_none());
    }

    #[test]
    fn shrink_averages_and_a_transparent_pixel_lends_no_color() {
        // Two pixels into one: red and white average to pink; red and a
        // transparent black stay red, half covered.
        let img = Rgba {
            width: 2,
            height: 1,
            pixels: vec![255, 0, 0, 255, 255, 255, 255, 255],
        };
        assert_eq!(shrink(&img, 1, 1).unwrap().pixels, vec![255, 128, 128, 255]);
        let img = Rgba {
            width: 2,
            height: 1,
            pixels: vec![255, 0, 0, 255, 0, 0, 0, 0],
        };
        assert_eq!(shrink(&img, 1, 1).unwrap().pixels, vec![255, 0, 0, 128]);
    }

    #[test]
    fn shrink_by_an_uneven_ratio_covers_every_pixel() {
        let img = shrink(&rgba(7, 5, [10, 20, 30, 255]), 3, 3).unwrap();
        assert_eq!((img.width, img.height), (3, 3));
        assert!(img.pixels.chunks_exact(4).all(|p| p == [10, 20, 30, 255]));
    }

    fn solid(w: u32, h: u32, rgba: [u8; 4]) -> Arc<ImageData> {
        let bytes: Vec<u8> = std::iter::repeat_n(rgba, (w * h) as usize)
            .flatten()
            .collect();
        Arc::new(ImageData::new(32, w, h, bytes))
    }

    fn whole(image: Arc<ImageData>, cols: u16, rows: u16) -> ImageDraw {
        let src = [0, 0, image.width, image.height];
        ImageDraw {
            image,
            placement: 1,
            grid: (cols, rows),
            src,
            part: [0, 0, cols, rows],
            at: (0, 0),
            z: 0,
            offset: (0, 0),
            fit: Sizing::Stretch,
            placeholder: false,
            laid_out_cell: (10, 20),
        }
    }

    #[test]
    fn decodes_raw_pixels() {
        let rgb = ImageData::new(24, 2, 1, vec![1, 2, 3, 4, 5, 6]);
        assert_eq!(decode(&rgb).unwrap().pixels, [1, 2, 3, 255, 4, 5, 6, 255]);
        let rgba = ImageData::new(32, 1, 1, vec![9, 8, 7, 6]);
        assert_eq!(decode(&rgba).unwrap().pixels, [9, 8, 7, 6]);
    }

    #[test]
    fn decodes_png() {
        let mut png_bytes = Vec::new();
        {
            let mut enc = png::Encoder::new(&mut png_bytes, 2, 2);
            enc.set_color(png::ColorType::Rgb);
            enc.set_depth(png::BitDepth::Eight);
            let mut w = enc.write_header().unwrap();
            w.write_image_data(&[255, 0, 0, 0, 255, 0, 0, 0, 255, 9, 9, 9])
                .unwrap();
        }
        let image = ImageData::new(100, 2, 2, png_bytes);
        let rgba = decode(&image).unwrap();
        assert_eq!((rgba.width, rgba.height), (2, 2));
        assert_eq!(&rgba.pixels[..8], &[255, 0, 0, 255, 0, 255, 0, 255]);
    }

    #[test]
    fn pixels_fill_the_parts_cells() {
        // A 1x1 green image stretched over 2x1 cells of 3x2 px: 6x2 px.
        let draw = whole(solid(1, 1, [0, 200, 0, 255]), 2, 1);
        let px = pixels(&draw, (3, 2)).unwrap();
        assert_eq!(px.len(), 6 * 2 * 4);
        assert!(px.chunks_exact(4).all(|p| p == [0, 200, 0, 255]));
    }

    #[test]
    fn half_blocks_average_each_half_cell() {
        // 10x20 px cells; a 10x20 image: top half red, bottom half blue.
        let mut bytes = Vec::new();
        for y in 0..20 {
            for _ in 0..10 {
                bytes.extend(if y < 10 {
                    [255, 0, 0, 255]
                } else {
                    [0, 0, 255, 255]
                });
            }
        }
        let image = Arc::new(ImageData::new(32, 10, 20, bytes));
        let cells = half_blocks(&whole(image, 1, 1), (10, 20)).unwrap();
        assert_eq!(&cells[..], &[255, 0, 0, 255, 0, 0, 255, 255]);
    }

    #[test]
    fn a_thin_line_keeps_its_color_in_a_half_block() {
        // A 10x20 px cell, clear but for a red line three pixel rows thick
        // in its upper half: the upper half is that red, fully opaque, not
        // three tenths of it; the lower half stays clear.
        let mut pixels = vec![0u8; 10 * 20 * 4];
        for y in 3..6 {
            for x in 0..10 {
                let i = (y * 10 + x) * 4;
                pixels[i..i + 4].copy_from_slice(&[255, 0, 0, 255]);
            }
        }
        let image = Arc::new(ImageData::new(32, 10, 20, pixels));
        let cells = half_blocks(&whole(image, 1, 1), (10, 20)).unwrap();
        assert_eq!(&cells[0..4], &[255, 0, 0, 255]);
        assert_eq!(cells[7], 0);
    }

    #[test]
    fn half_blocks_are_clear_beside_the_image() {
        // A 20x20 px image at its own size in a 3x1 placement of 10x20
        // cells (30x20 px) fills the first two cells.
        let mut draw = whole(solid(20, 20, [0, 255, 0, 255]), 3, 1);
        draw.fit = Sizing::Natural;
        let cells = half_blocks(&draw, (10, 20)).unwrap();
        assert_eq!(cells[3], 255, "first cell opaque");
        assert_eq!(cells[11], 255, "second cell opaque");
        assert_eq!(cells[19], 0, "third cell clear");
    }

    #[test]
    fn sixel_covers_every_pixel_row_in_whole_bands() {
        let draw = whole(solid(10, 20, [255, 255, 255, 255]), 1, 1);
        let six = sixel(&draw, (10, 20)).unwrap();
        let text = String::from_utf8_lossy(&six);
        assert!(
            text.starts_with("\x1bP0;1;0q\"1;1;10;24#251;2;100;100;100"),
            "{text}"
        );
        // 20 rows: 3 full bands of 6, then one of 2 (the rest transparent).
        assert_eq!(text.matches("#251!10~-").count(), 3, "{text}");
        assert!(text.contains("#251!10B-"), "{text}");
        assert!(text.ends_with("\x1b\\"));
    }

    /// **A flat dark page is one color in sixel**, not the cube's two
    /// nearest greys dithered into a checkerboard.
    #[test]
    fn a_flat_color_the_cube_lacks_is_drawn_exactly() {
        let draw = whole(solid(12, 12, [30, 30, 30, 255]), 1, 1);
        let six = sixel(&draw, (12, 12)).unwrap();
        let text = String::from_utf8_lossy(&six);
        // One register, its own: 30/255 is 12%.
        assert!(text.contains("#252;2;12;12;12"), "{text}");
        assert_eq!(text.matches(";2;").count(), 1, "one color defined: {text}");
        assert_eq!(
            text.matches("#252!12~-").count(),
            2,
            "every band in it: {text}"
        );
    }

    /// What is left of the picture is still dithered on the cube: a
    /// color covering less than a hundredth of it gets no register.
    #[test]
    fn only_the_common_colors_get_registers() {
        let mut px = vec![None; 1000];
        for p in px.iter_mut().take(995) {
            *p = Some([30, 30, 30]);
        }
        for p in px.iter_mut().skip(995) {
            *p = Some([200, 10, 10]);
        }
        assert_eq!(flat_colors(&px), vec![[30, 30, 30]]);
        // White and black are the cube's own.
        assert!(in_cube([255, 255, 255]) && in_cube([0, 0, 0]));
        assert!(!in_cube([30, 30, 30]));
    }

    #[test]
    fn transparent_pixels_are_not_drawn_in_sixel() {
        let draw = whole(solid(10, 6, [0, 0, 0, 0]), 1, 1);
        let six = sixel(&draw, (10, 6)).unwrap();
        let text = String::from_utf8_lossy(&six);
        assert!(!text.contains('#'), "{text}");
    }
}
