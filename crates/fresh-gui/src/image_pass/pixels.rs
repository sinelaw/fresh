//! The CPU side of an upload: an image's rectangle cut out, premultiplied,
//! and halved into a mip chain; and the cells images go under text in.

use super::frame::{GuiImage, Palette};

/// One RGBA texel per grid cell: the background of each cell an image goes
/// under text in (alpha 255), clear elsewhere.
pub(super) fn cell_background_texels(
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

/// The image's region, cut to the image; `None` when nothing of it is left
/// or the pixels are short.
pub(super) fn clamp_region(image: &GuiImage) -> Option<[u32; 4]> {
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
pub(super) fn crop(rgba: &[u8], width: u32, region: [u32; 4]) -> Vec<u8> {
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
pub(super) fn premultiplied(rgba: &[u8]) -> Vec<u8> {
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
pub(super) fn mip_chain(
    rgba: Vec<u8>,
    w: u32,
    h: u32,
    max_dim: u32,
    mips: bool,
) -> Vec<(Vec<u8>, u32, u32)> {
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
    use std::sync::Arc;

    use ratatui::style::Color;

    use super::*;
    use crate::image_pass::frame::UnderText;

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
}
