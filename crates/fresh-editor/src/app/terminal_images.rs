//! Pictures from terminal programs, on the screen Fresh itself runs in.
//!
//! A terminal pane knows where its program's images are (see
//! `services::terminal::graphics`); this puts them on screen, by the
//! best means the outer terminal has ([`GraphicsBackend`]):
//!
//! - **Kitty graphics** — the outer terminal is sent each image once and a
//!   placement for each visible piece of it, positioned and cropped to what
//!   the frame shows. Moved, re-cropped and deleted as the frame changes.
//! - **Sixel** — each visible piece is rasterized at the cell size and drawn
//!   after the frame's cells; redrawn whenever the cells under it change
//!   (writing a cell erases the pixels over it), and the cells it no longer
//!   covers are rewritten so nothing is left behind.
//! - **Half blocks** — each cell under the image becomes `▀` in the colors of
//!   its upper and lower half, straight into the frame's cells. Works in any
//!   terminal and in the GUI and web frontends, which draw cells.
//!
//! # Covered pieces
//!
//! The pane paints first and the frame's layers — popups, menus, other
//! windows — paint over it. The first two backends draw over the finished
//! frame, so they must leave out what a layer covers. When a pane records an
//! image piece it keeps a signature of each cell under it; once the frame is
//! done, a cell whose signature changed was painted over, and the piece is cut
//! into the rectangles that weren't ([`visible_pieces`]). Half blocks need
//! none of this: they are cells, and layers paint over them like any other.
//!
//! # Animations
//!
//! The frame's animations run after the pieces are found, and a slide moves
//! the cells of its area — a tab switch pushes the incoming pane in and the
//! outgoing one out. The first two backends follow ([`ImageCompositor::
//! follow_motions`]): a piece in a slid area moves as far as its cells did
//! and is cut to the area, and the pieces the last frame showed there go out
//! with the outgoing content. Under the wave, which scatters cells, they are
//! left out. Half blocks and placeholder cells are cells, and move by
//! themselves.

use crate::services::terminal::graphics::command::{kitty_command, kitty_transmit};
use crate::services::terminal::graphics::image::{Fit, ImageData};
use crate::services::terminal::graphics::render as image_render;
use crate::services::terminal::{GraphicsBackend, GraphicsHost, ImageDraw, PaintedImage};
use crate::view::animation::{AreaMotion, CellMotion};
use ratatui::buffer::{Buffer, Cell};
use ratatui::layout::{Position, Rect};
use ratatui::style::{Color, Modifier};
use std::collections::HashMap;
use std::sync::{Arc, Weak};

/// Paint the images a terminal pane shows: `draws` are in the pane's cells,
/// `area` is where the pane is. With `to_screen` (the frame for the outer
/// terminal, rather than cells for the web) and a backend that draws on the
/// outer terminal, the pieces are recorded on `host` for
/// [`ImageCompositor::finish_frame`]; otherwise they become half blocks.
pub(crate) fn paint_pane_images(
    buf: &mut Buffer,
    area: Rect,
    draws: Vec<ImageDraw>,
    host: &GraphicsHost,
    to_screen: bool,
    default_bg: Option<Color>,
) {
    let backend = host.backend();
    if !host.accepts_images() || draws.is_empty() {
        return;
    }
    let cell = host.layout_cell_size();
    let as_cells = !to_screen
        || match backend {
            GraphicsBackend::Kitty => false,
            // Sixel is drawn in pixels: without the real cell size it would
            // come out the wrong size. So is what a frontend draws.
            GraphicsBackend::Sixel | GraphicsBackend::Frontend => host.cell_size().is_none(),
            _ => true,
        };
    for draw in draws {
        let Some(mut draw) = draw.clip(area.width, area.height) else {
            continue;
        };
        draw.at = (draw.at.0 + i32::from(area.x), draw.at.1 + i32::from(area.y));
        if as_cells {
            paint_half_blocks(buf, &draw, cell, default_bg);
        } else if draw.placeholder && backend == GraphicsBackend::Kitty {
            // The program's own placeholder cells: hand them to the outer
            // kitty as placeholder cells naming its copy of the image, and
            // it draws them exactly as it would have. They are cells, so
            // whatever paints over them covers them.
            paint_placeholder_cells(buf, &draw, host);
            host.record_painted(PaintedImage {
                draw,
                snapshot: Vec::new(),
                covers_from: 0,
            });
        } else {
            let snapshot = cells_of(&draw)
                .map(|p| buf.cell(p).cloned().unwrap_or_default())
                .collect();
            host.record_painted(PaintedImage {
                draw,
                snapshot,
                covers_from: 0,
            });
        }
    }
}

/// The placement id a virtual placement has on an outer kitty: placeholder
/// cells carry it in their underline color, so within 24 bits, and never 0.
fn kitty_virtual_placement(draw: &ImageDraw) -> u32 {
    (draw.placement & 0x00FF_FFFF).max(1)
}

/// Unicode placeholder cells for `draw`'s part of its virtual placement,
/// naming the outer kitty's image (foreground) and placement (underline
/// color), each with its row and column diacritics.
fn paint_placeholder_cells(buf: &mut Buffer, draw: &ImageDraw, host: &GraphicsHost) {
    use crate::services::terminal::graphics::placeholder::{diacritic, PLACEHOLDER};
    let id = host.kitty_image_id(draw.image.key());
    let p = kitty_virtual_placement(draw);
    let rgb = |v: u32| Color::Rgb((v >> 16) as u8, (v >> 8) as u8, v as u8);
    let [c0, r0, cols, _] = draw.part;
    for (i, pos) in cells_of(draw).enumerate() {
        let (r, c) = (i / usize::from(cols), i % usize::from(cols));
        let (Some(row), Some(col)) = (
            diacritic(usize::from(r0) + r),
            diacritic(usize::from(c0) + c),
        ) else {
            continue;
        };
        let Some(target) = buf.cell_mut(pos) else {
            continue;
        };
        target.set_symbol(&[PLACEHOLDER, row, col].iter().collect::<String>());
        target.fg = rgb(id);
        target.underline_color = rgb(p);
        target.modifier = Modifier::empty();
    }
}

/// The backgrounds of the cells under a piece (row by row), for a frontend
/// that draws an image under text (`z < 0`) in pixels: in each cell, the
/// image goes over the background and under whatever else the frame drew
/// there (text), as kitty draws it. A reversed cell's background is drawn
/// in its foreground color. (Only the colors reach the frontend: a reversed
/// cell with the default foreground reads as the default background, and
/// hides the image there.)
fn cell_backgrounds(buf: &Buffer, draw: &ImageDraw) -> Vec<Color> {
    cells_of(draw)
        .map(|p| {
            buf.cell(p).map_or(Color::Reset, |c| {
                if c.modifier.contains(Modifier::REVERSED) {
                    c.fg
                } else {
                    c.bg
                }
            })
        })
        .collect()
}

/// The cells a (clipped, frame-positioned) piece covers, row by row.
fn cells_of(draw: &ImageDraw) -> impl Iterator<Item = Position> + '_ {
    let [_, _, cols, rows] = draw.part;
    let (x, y) = (draw.at.0 as u16, draw.at.1 as u16);
    (0..rows).flat_map(move |r| (0..cols).map(move |c| Position::new(x + c, y + r)))
}

fn paint_half_blocks(
    buf: &mut Buffer,
    draw: &ImageDraw,
    cell: (u16, u16),
    default_bg: Option<Color>,
) {
    let Some(halves) = image_render::half_blocks(draw, cell) else {
        return;
    };
    let cols = usize::from(draw.part[2]);
    for (i, pos) in cells_of(draw).enumerate() {
        let (r, c) = (i / cols, i % cols);
        let k = (r * cols + c) * 8;
        let (top, bottom) = (&halves[k..k + 4], &halves[k + 4..k + 8]);
        if top[3] == 0 && bottom[3] == 0 {
            continue;
        }
        let Some(target) = buf.cell_mut(pos) else {
            continue;
        };
        // Below text: only where there is none.
        if draw.z < 0 && target.symbol() != " " {
            continue;
        }
        let under = rgb(target.bg)
            .or_else(|| default_bg.and_then(rgb))
            .unwrap_or((0, 0, 0));
        target.set_symbol("▀");
        target.fg = blend(top, under);
        target.bg = blend(bottom, under);
        target.modifier = Modifier::empty();
        target.underline_color = Color::Reset;
    }
}

fn rgb(color: Color) -> Option<(u8, u8, u8)> {
    match color {
        Color::Rgb(r, g, b) => Some((r, g, b)),
        _ => None,
    }
}

fn blend(px: &[u8], under: (u8, u8, u8)) -> Color {
    let a = u32::from(px[3]);
    let mix = |p: u8, u: u8| ((u32::from(p) * a + u32::from(u) * (255 - a)) / 255) as u8;
    Color::Rgb(
        mix(px[0], under.0),
        mix(px[1], under.1),
        mix(px[2], under.2),
    )
}

/// Whether a (frame-positioned) piece covers any cell of `area`.
fn overlaps(draw: &ImageDraw, area: Rect) -> bool {
    let [_, _, cols, rows] = draw.part;
    let (x, y) = (i64::from(draw.at.0), i64::from(draw.at.1));
    x < i64::from(area.right())
        && x + i64::from(cols) > i64::from(area.x)
        && y < i64::from(area.bottom())
        && y + i64::from(rows) > i64::from(area.y)
}

/// The parts of a (frame-positioned) piece outside `area`: the rows above
/// and below it, and beside it on its rows.
fn outside(draw: &ImageDraw, area: Rect) -> Vec<ImageDraw> {
    let [_, _, cols, rows] = draw.part;
    let (x0, y0) = (i64::from(draw.at.0), i64::from(draw.at.1));
    let (x1, y1) = (x0 + i64::from(cols), y0 + i64::from(rows));
    let (ax0, ay0) = (i64::from(area.x), i64::from(area.y));
    let (ax1, ay1) = (i64::from(area.right()), i64::from(area.bottom()));
    let (my0, my1) = (y0.max(ay0), y1.min(ay1));
    let bands = [
        (x0, y0, x1, y1.min(ay0)),
        (x0, y0.max(ay1), x1, y1),
        (x0, my0, x1.min(ax0), my1),
        (x0.max(ax1), my0, x1, my1),
    ];
    bands
        .into_iter()
        .filter(|&(l, t, r, b)| l < r && t < b && l >= 0 && t >= 0)
        .filter_map(|(l, t, r, b)| {
            let rect = Rect::new(l as u16, t as u16, (r - l) as u16, (b - t) as u16);
            moved_within(draw, (0, 0), rect)
        })
        .collect()
}

/// `draw` moved `by` (columns, rows) and cut to `area`, if any of it is
/// still in it.
fn moved_within(draw: &ImageDraw, by: (i32, i32), area: Rect) -> Option<ImageDraw> {
    let mut local = draw.clone();
    local.at = (
        draw.at.0 + by.0 - i32::from(area.x),
        draw.at.1 + by.1 - i32::from(area.y),
    );
    let mut out = local.clip(area.width, area.height)?;
    out.at = (out.at.0 + i32::from(area.x), out.at.1 + i32::from(area.y));
    Some(out)
}

/// Identifies a piece across frames: the image, its placement, which
/// showing of that placement this frame (one terminal can be in two
/// panes), and which uncovered rectangle of it.
type PieceKey = (u64, u32, u32, u32);

/// The parts of each painted piece nothing painted over since, as
/// rectangles. Painted over: a cell that is no longer what the pane left
/// there, or one of the frame's `covers` painted after the piece (which a
/// cell can't always tell: see [`GraphicsHost::record_cover`]).
fn visible_pieces(
    buf: &Buffer,
    painted: Vec<PaintedImage>,
    covers: &[Rect],
) -> Vec<(PieceKey, ImageDraw)> {
    let mut seen: HashMap<(u64, u32), u32> = HashMap::new();
    let mut out = Vec::new();
    for PaintedImage {
        draw,
        snapshot,
        covers_from,
    } in painted
    {
        let showing = seen.entry((draw.image.key(), draw.placement)).or_insert(0);
        let base = (draw.image.key(), draw.placement, *showing);
        *showing += 1;
        let [c0, r0, cols, rows] = draw.part;
        let over: Vec<Rect> = covers
            .get(covers_from..)
            .unwrap_or_default()
            .iter()
            .copied()
            .filter(|&c| overlaps(&draw, c))
            .collect();
        let clear: Vec<bool> = cells_of(&draw)
            .zip(&snapshot)
            .map(|(p, cell)| buf.cell(p) == Some(cell) && !over.iter().any(|c| c.contains(p)))
            .collect();
        if clear.iter().all(|&v| v) {
            out.push(((base.0, base.1, base.2, 0), draw));
            continue;
        }
        // Runs of uncovered cells per row, stacked into rectangles where
        // consecutive rows have the same run.
        let mut rects: Vec<[u16; 4]> = Vec::new(); // col, row, width, height (in the piece)
        for r in 0..rows {
            let mut c = 0;
            while c < cols {
                let at = |c: u16| clear[usize::from(r) * usize::from(cols) + usize::from(c)];
                if !at(c) {
                    c += 1;
                    continue;
                }
                let start = c;
                while c < cols && at(c) {
                    c += 1;
                }
                let width = c - start;
                match rects
                    .iter_mut()
                    .find(|q| q[0] == start && q[2] == width && q[1] + q[3] == r)
                {
                    Some(q) => q[3] += 1,
                    None => rects.push([start, r, width, 1]),
                }
            }
        }
        for (n, [x, y, w, h]) in rects.into_iter().enumerate() {
            let mut piece = draw.clone();
            piece.part = [c0 + x, r0 + y, w, h];
            piece.at = (draw.at.0 + i32::from(x), draw.at.1 + i32::from(y));
            out.push(((base.0, base.1, base.2, n as u32 + 1), piece));
        }
    }
    out
}

/// A frame's pieces and virtual placements.
type Shown = (Vec<(PieceKey, ImageDraw)>, Vec<ImageDraw>);

struct KittyImage {
    id: u32,
    image: Weak<ImageData>,
    /// The outer terminal has it (not since it was last cleared).
    sent: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct KittyPlacement {
    image: u32,
    p: u32,
    at: (u16, u16),
    control: String,
}

struct SixelShown {
    key: PieceKey,
    at: (u16, u16),
    size: (u16, u16),
    bytes: Arc<Vec<u8>>,
    /// The cells under it as the frame that drew it left them.
    cells: Vec<Cell>,
}

/// What Fresh has put on the outer terminal, kept across frames so each
/// frame sends only the changes.
#[derive(Default)]
pub(crate) struct ImageCompositor {
    /// This frame's uncovered pieces, found before the frame's colors were
    /// converted for the terminal (the cell signatures are of the colors
    /// the panes painted).
    pieces: Vec<(PieceKey, ImageDraw)>,
    area: Option<Rect>,
    /// This frame's virtual placements (the program's placeholder cells),
    /// for an outer kitty.
    virtuals: Vec<ImageDraw>,
    kitty_images: HashMap<u64, KittyImage>,
    kitty_shown: HashMap<PieceKey, KittyPlacement>,
    /// The virtual placements on the outer kitty: (image, placement) → the
    /// command that made it.
    virtual_shown: HashMap<(u64, u32), String>,
    next_placement_id: u32,
    sixel_shown: Vec<SixelShown>,
    /// The images the painted panes hold this frame, shown or not.
    held: Vec<Arc<ImageData>>,
    /// What the last finished frame showed: its pieces and virtual
    /// placements, after the animations moved them.
    last_shown: Vec<(PieceKey, ImageDraw)>,
    last_virtuals: Vec<ImageDraw>,
    /// The pieces and virtual placements a running slide pushes out, taken
    /// from what was on screen in its area when it began to show the
    /// outgoing content, unmoved.
    outgoing: HashMap<(Rect, std::time::Instant), Shown>,
    /// The images the last frame could have sent ahead but didn't, weakly:
    /// whether one is ready to go now is read off it when asked
    /// ([`Self::wants_frame`]), never remembered.
    ahead: Vec<Weak<ImageData>>,
    /// The last finished frame's uncovered pieces, for a frontend that draws
    /// them itself ([`GraphicsBackend::Frontend`]); one under text with the
    /// backgrounds of its cells ([`cell_backgrounds`]).
    frontend: Vec<(ImageDraw, Option<Vec<Color>>)>,
}

/// Up to how much of an outer kitty Fresh fills with images sent ahead of
/// showing them, in pixel bytes (kitty's own quota is 320 MB): an image goes
/// ahead only if it fits under this with everything already sent.
const AHEAD_BUDGET: usize = 128 << 20;

impl ImageCompositor {
    /// After the panes and layers are painted, before the frame's colors are
    /// converted: find what of each painted image is still uncovered.
    pub(crate) fn collect(&mut self, buf: &Buffer, host: &GraphicsHost) {
        // Placeholder cells handed to an outer kitty as such; under sixel a
        // placeholder image is a piece like any other.
        let kitty = host.backend() == GraphicsBackend::Kitty;
        let covers = host.take_covers();
        let (virtuals, painted): (Vec<PaintedImage>, Vec<PaintedImage>) = host
            .take_painted()
            .into_iter()
            .partition(|p| kitty && p.draw.placeholder);
        self.virtuals = virtuals.into_iter().map(|p| p.draw).collect();
        self.pieces = visible_pieces(buf, painted, &covers);
        self.held = host.take_held();
    }

    /// After the frame's animations ran: move this frame's pieces as the
    /// animations moved the cells under them (`motions`, in the order the
    /// effects were applied), and add the pieces a slide pushes out. Called
    /// every frame, with no motions when nothing is animating. `screen` is
    /// the frame's area: an effect's area may outlast a resize.
    ///
    /// Under sixel, a piece the slide is moving is left out until it comes
    /// to rest: sixel draws pixels, and every frame of the slide would
    /// encode the image afresh at another crop.
    pub(crate) fn follow_motions(&mut self, motions: &[AreaMotion], screen: Rect, sixel: bool) {
        let mut outgoing_now = HashMap::new();
        for m in motions {
            let area = m.area.intersection(screen);
            let mut next = Vec::new();
            for (key, draw) in std::mem::take(&mut self.pieces) {
                if !overlaps(&draw, area) {
                    next.push((key, draw));
                    continue;
                }
                // What is outside the area stays where it is.
                next.extend(outside(&draw, area).into_iter().map(|rest| (key, rest)));
                if let CellMotion::Shift { incoming, .. } = m.motion {
                    if sixel && incoming != (0, 0) {
                        continue;
                    }
                    if let Some(moved) = moved_within(&draw, incoming, area) {
                        next.push((key, moved));
                    }
                }
            }
            self.pieces = next;
            let CellMotion::Shift {
                outgoing: Some(by), ..
            } = m.motion
            else {
                continue;
            };
            // The first frame that shows the outgoing content: what the
            // last frame showed in the area is what goes out.
            let name = (m.area, m.started);
            let (pieces, virtuals) = self.outgoing.remove(&name).unwrap_or_else(|| {
                (
                    self.last_shown
                        .iter()
                        .filter_map(|(key, draw)| {
                            moved_within(draw, (0, 0), area).map(|d| (*key, d))
                        })
                        .collect(),
                    self.last_virtuals
                        .iter()
                        .filter(|draw| overlaps(draw, area))
                        .cloned()
                        .collect(),
                )
            });
            // Into this frame's pieces now, so the effects after this one
            // move them too.
            if !sixel {
                self.pieces.extend(
                    pieces
                        .iter()
                        .filter_map(|(key, draw)| moved_within(draw, by, area).map(|d| (*key, d))),
                );
            }
            for draw in &virtuals {
                let same = |v: &ImageDraw| {
                    v.image.key() == draw.image.key() && v.placement == draw.placement
                };
                if !self.virtuals.iter().any(same) {
                    self.virtuals.push(draw.clone());
                }
            }
            outgoing_now.insert(name, (pieces, virtuals));
        }
        self.outgoing = outgoing_now;
        if !motions.is_empty() {
            // A piece cut around an area, or going out while the same one
            // comes in elsewhere (one terminal in two panes), is shown more
            // than once: each showing is a piece of its own. The first
            // keeps its key, so a piece at rest keeps its placement.
            let mut seen = std::collections::HashSet::new();
            for (key, _) in &mut self.pieces {
                while !seen.insert(*key) {
                    key.3 = key.3.wrapping_add(1 << 16);
                }
            }
        }
    }

    /// Whether a frame is wanted to send an image ahead of showing it (see
    /// [`Self::kitty_frame`]), when nothing else asks for one: one the last
    /// frame left is ready to go now. One still being compressed asks for
    /// nothing until it is done; the loop's idle wait notices then.
    pub(crate) fn wants_frame(&self) -> bool {
        let room = self.ahead_room();
        self.ahead.iter().filter_map(Weak::upgrade).any(|image| {
            image.compressed_ready() && !self.is_sent(&image) && image.pixel_bytes() <= room
        })
    }

    /// The outer kitty has `image` from Fresh.
    fn is_sent(&self, image: &ImageData) -> bool {
        self.kitty_images
            .get(&image.key())
            .is_some_and(|known| known.sent)
    }

    /// How much more may be sent ahead ([`AHEAD_BUDGET`]).
    fn ahead_room(&self) -> usize {
        AHEAD_BUDGET.saturating_sub(self.sent_pixel_bytes())
    }

    /// The outer terminal forgot everything Fresh drew on it (the screen was
    /// cleared or resized): send it all again with the next frame.
    pub(crate) fn reset(&mut self) {
        for image in self.kitty_images.values_mut() {
            image.sent = false;
        }
        self.kitty_shown.clear();
        self.virtual_shown.clear();
        self.sixel_shown.clear();
    }

    /// The finished frame is `buf`: the bytes to write to the outer terminal
    /// after the frame's cells. Empty when nothing changed.
    pub(crate) fn finish_frame(&mut self, buf: &Buffer, host: &GraphicsHost) -> Vec<u8> {
        if self.area != Some(buf.area) {
            // A resize clears the screen, and the outer terminal's images
            // with it.
            self.reset();
            self.area = Some(buf.area);
        }
        let pieces = std::mem::take(&mut self.pieces);
        let cell = host.layout_cell_size();
        let mut out = Vec::new();
        let virtuals = std::mem::take(&mut self.virtuals);
        self.last_shown.clone_from(&pieces);
        self.last_virtuals.clone_from(&virtuals);
        if host.backend() == GraphicsBackend::Frontend {
            // The frontend draws them: nothing goes to a terminal. In the
            // order to draw them: lowest z first, so higher ones go over.
            self.frontend = pieces
                .into_iter()
                .map(|(_, draw)| {
                    let under = (draw.z < 0).then(|| cell_backgrounds(buf, &draw));
                    (draw, under)
                })
                .collect();
            self.frontend.sort_by_key(|(draw, _)| draw.z);
            return Vec::new();
        }
        // Not drawn by a frontend any more: let go of the images it held.
        self.frontend.clear();
        let (kitty, sixel): (&[_], &[_]) = match host.backend() {
            GraphicsBackend::Kitty => (&pieces, &[]),
            GraphicsBackend::Sixel => (&[], &pieces),
            _ => (&[], &[]),
        };
        let virtuals: &[ImageDraw] = if host.backend() == GraphicsBackend::Kitty {
            &virtuals
        } else {
            &[]
        };
        self.kitty_frame(kitty, virtuals, cell, host, &mut out);
        self.sixel_frame(buf, sixel, cell, &mut out);
        if out.is_empty() {
            return out;
        }
        // Save and restore the cursor (and attributes) around it all.
        let mut wrapped = b"\x1b7".to_vec();
        wrapped.extend(out);
        wrapped.extend_from_slice(b"\x1b8");
        wrapped
    }

    /// The last finished frame's uncovered pieces, in frame cells, for a
    /// frontend that draws them itself (the GUI's `frame_images`), lowest z
    /// first; one under text with the backgrounds of its cells, row by row.
    #[cfg_attr(not(feature = "gui"), allow(dead_code))]
    pub(crate) fn frontend_pieces(&self) -> &[(ImageDraw, Option<Vec<Color>>)] {
        &self.frontend
    }

    /// Delete everything Fresh put on the outer terminal, for when it exits.
    pub(crate) fn teardown(&mut self) -> Vec<u8> {
        let mut out = Vec::new();
        for image in self.kitty_images.values() {
            out.extend(kitty_command(&format!("a=d,d=I,i={},q=2", image.id), &[]));
        }
        self.kitty_images.clear();
        self.kitty_shown.clear();
        self.virtual_shown.clear();
        self.sixel_shown.clear();
        out
    }

    /// An id for a placement Fresh positions itself — above the 24 bits
    /// virtual placements' ids use, so the two never meet.
    fn alloc_placement_id(&mut self) -> u32 {
        self.next_placement_id = self.next_placement_id.wrapping_add(1);
        0x0100_0000 | (self.next_placement_id & 0x00FF_FFFF)
    }

    /// The outer kitty's id for `image`, sending it the image first if it
    /// doesn't have it; and whether it was sent now.
    fn ensure_kitty_image(
        &mut self,
        image: &Arc<ImageData>,
        host: &GraphicsHost,
        out: &mut Vec<u8>,
    ) -> (u32, bool) {
        let id = host.kitty_image_id(image.key());
        let entry = self
            .kitty_images
            .entry(image.key())
            .or_insert_with(|| KittyImage {
                id,
                image: Arc::downgrade(image),
                sent: false,
            });
        let send = !entry.sent;
        if send {
            out.extend(kitty_transmit(image, id));
            entry.sent = true;
        }
        (id, send)
    }

    /// Pixel bytes of the images the outer kitty has from Fresh.
    fn sent_pixel_bytes(&self) -> usize {
        self.kitty_images
            .values()
            .filter(|image| image.sent)
            .filter_map(|image| image.image.upgrade())
            .map(|image| image.pixel_bytes())
            .fold(0, usize::saturating_add)
    }

    fn kitty_frame(
        &mut self,
        pieces: &[(PieceKey, ImageDraw)],
        virtuals: &[ImageDraw],
        cell: (u16, u16),
        host: &GraphicsHost,
        out: &mut Vec<u8>,
    ) {
        let mut shown = HashMap::new();
        let mut transmitted = false;
        for (key, draw) in pieces {
            // The size as the program gave it, so the outer kitty sizes the
            // image as it would have (its own size, one side following the
            // other's aspect, or stretched); a piece names its own cells
            // the same way, with the source cut to what it shows.
            //
            // Laid out with another cell size (the outer terminal's font
            // changed since), the placement keeps its cells, as kitty keeps
            // them when its own font changes: the outer kitty is given them,
            // or it would draw the image at the old size in pixels, over the
            // cells below and beside it.
            let relaid = draw.laid_out_cell != cell;
            let (cols, rows, src, offset) = if draw.is_whole() && !relaid {
                (draw.grid.0, draw.grid.1, draw.src, draw.offset)
            } else {
                let Some(src) = draw.part_source(cell) else {
                    continue;
                };
                let (ox, oy) = if relaid {
                    // Within the first cell, as kitty wants it.
                    let (ox, oy) = draw.origin(cell);
                    (
                        (ox.round() as u32).min(u32::from(cell.0).saturating_sub(1)),
                        (oy.round() as u32).min(u32::from(cell.1).saturating_sub(1)),
                    )
                } else {
                    draw.offset
                };
                let offset = (
                    if draw.part[0] == 0 { ox } else { 0 },
                    if draw.part[1] == 0 { oy } else { 0 },
                );
                (draw.part[2], draw.part[3], src, offset)
            };
            let size = match draw.fit {
                // Its cells, at its own aspect (`ImageDraw::scale`): the one
                // side that binds, the other following.
                Fit::Natural | Fit::Width | Fit::Height if relaid => {
                    let across = f64::from(cols) * f64::from(cell.0) / f64::from(src[2].max(1));
                    let down = f64::from(rows) * f64::from(cell.1) / f64::from(src[3].max(1));
                    if across <= down {
                        format!(",c={cols}")
                    } else {
                        format!(",r={rows}")
                    }
                }
                Fit::Natural => String::new(),
                Fit::Width => format!(",c={cols}"),
                Fit::Height => format!(",r={rows}"),
                Fit::Stretch | Fit::Contain => format!(",c={cols},r={rows}"),
            };
            let (image_id, sent) = self.ensure_kitty_image(&draw.image, host, out);
            transmitted |= sent;
            let mut control = format!(
                "a=p,q=2,C=1,i={image_id}{size},x={},y={},w={},h={}",
                src[0], src[1], src[2], src[3]
            );
            if offset.0 != 0 {
                control.push_str(&format!(",X={}", offset.0));
            }
            if offset.1 != 0 {
                control.push_str(&format!(",Y={}", offset.1));
            }
            if draw.z != 0 {
                control.push_str(&format!(",z={}", draw.z));
            }
            let p = match self.kitty_shown.get(key) {
                Some(old) if old.image == image_id => old.p,
                _ => self.alloc_placement_id(),
            };
            let placement = KittyPlacement {
                image: image_id,
                p,
                at: (draw.at.0 as u16, draw.at.1 as u16),
                control,
            };
            if self.kitty_shown.get(key) != Some(&placement) {
                cursor_to(out, placement.at);
                out.extend(kitty_command(&format!("{},p={p}", placement.control), &[]));
            }
            shown.insert(*key, placement);
        }
        for (key, old) in &self.kitty_shown {
            let replaced = shown
                .get(key)
                .is_some_and(|new| new.image == old.image && new.p == old.p);
            if !replaced {
                out.extend(kitty_command(
                    &format!("a=d,d=i,i={},p={},q=2", old.image, old.p),
                    &[],
                ));
            }
        }
        self.kitty_shown = shown;

        // Virtual placements for the placeholder cells the panes painted.
        let mut virtual_shown = HashMap::new();
        for draw in virtuals {
            let (image_id, sent) = self.ensure_kitty_image(&draw.image, host, out);
            transmitted |= sent;
            let p = kitty_virtual_placement(draw);
            let [x, y, w, h] = draw.src;
            let command = format!(
                "a=p,U=1,q=2,i={image_id},p={p},c={},r={},x={x},y={y},w={w},h={h}",
                draw.grid.0, draw.grid.1
            );
            let key = (draw.image.key(), p);
            if self.virtual_shown.get(&key) != Some(&command) {
                out.extend(kitty_command(&command, &[]));
            }
            virtual_shown.insert(key, command);
        }
        for key in self.virtual_shown.keys() {
            if !virtual_shown.contains_key(key) {
                if let Some(image) = self.kitty_images.get(&key.0) {
                    out.extend(kitty_command(
                        &format!("a=d,d=i,i={},p={},q=2", image.id, key.1),
                        &[],
                    ));
                }
            }
        }
        self.virtual_shown = virtual_shown;

        // Images the panes hold but don't show yet, such as a document
        // viewer's later pages: sent ahead, as the program sent them to a
        // kitty of its own, so the frame that first shows one doesn't carry
        // it (a page is half a megabyte compressed). One per frame, in a frame
        // that sent nothing for what it shows, only if it fits the budget,
        // and only once its compressed copy is made (started here on a thread
        // of its own if it isn't): no frame gets a second large write or
        // compresses a large image.
        let held = std::mem::take(&mut self.held);
        let room = self.ahead_room();
        let mut seen = std::collections::HashSet::new();
        let candidates: Vec<Arc<ImageData>> = held
            .into_iter()
            .filter(|image| seen.insert(image.key()))
            .filter(|image| !self.is_sent(image) && image.pixel_bytes() <= room)
            .collect();
        // Compressed ahead only as far as they fit the budget together.
        let mut left = room;
        for image in &candidates {
            if image.pixel_bytes() <= left {
                left -= image.pixel_bytes();
                image.compress_in_background();
            }
        }
        if !transmitted {
            if let Some(image) = candidates.iter().find(|image| image.compressed_ready()) {
                self.ensure_kitty_image(image, host, out);
            }
        }
        // Weakly, so an image a program dropped is deleted below as soon as
        // nothing else holds it.
        self.ahead = candidates.iter().map(Arc::downgrade).collect();
        drop(candidates);

        // Images no terminal holds any more.
        let gone: Vec<u64> = self
            .kitty_images
            .iter()
            .filter(|(_, image)| image.image.strong_count() == 0)
            .map(|(key, _)| *key)
            .collect();
        for key in gone {
            host.forget_kitty_image(key);
            // Deleted whether or not it counts as sent: after a clear it
            // doesn't, yet the outer kitty may still hold it, and deleting
            // an id it doesn't have is harmless.
            if let Some(image) = self.kitty_images.remove(&key) {
                out.extend(kitty_command(&format!("a=d,d=I,i={},q=2", image.id), &[]));
            }
        }
    }

    fn sixel_frame(
        &mut self,
        buf: &Buffer,
        pieces: &[(PieceKey, ImageDraw)],
        cell: (u16, u16),
        out: &mut Vec<u8>,
    ) {
        let bottom = buf.area.bottom();
        let mut now = Vec::new();
        for (key, draw) in pieces {
            let mut draw = draw.clone();
            // Keep off the last row: a terminal may scroll after an image
            // that reaches it, and the last sixel band can reach a row past
            // the image.
            let room = bottom.saturating_sub(2).saturating_sub(draw.at.1 as u16);
            draw.part[3] = draw.part[3].min(room);
            if draw.part[3] == 0 {
                continue;
            }
            let Some(bytes) = image_render::sixel(&draw, cell) else {
                continue;
            };
            let cells = cells_of(&draw)
                .map(|p| buf.cell(p).cloned().unwrap_or_default())
                .collect();
            now.push(SixelShown {
                key: *key,
                at: (draw.at.0 as u16, draw.at.1 as u16),
                size: (draw.part[2], draw.part[3]),
                bytes,
                cells,
            });
        }
        let same = now.len() == self.sixel_shown.len()
            && now.iter().zip(&self.sixel_shown).all(|(a, b)| {
                a.key == b.key
                    && a.at == b.at
                    && a.size == b.size
                    && Arc::ptr_eq(&a.bytes, &b.bytes)
                    && a.cells == b.cells
            });
        if same {
            return;
        }
        // Pixels stay until their cell is written, and the frame only writes
        // cells that changed: rewrite every cell the old images covered. Even
        // the ones a new image covers again — sixel draws whole bands of six
        // pixel rows, so a new image can leave the bottom of its last row
        // undrawn, and an old image would show through there.
        for old in &self.sixel_shown {
            for y in old.at.1..old.at.1 + old.size.1 {
                // Start at a wide character the image's left edge cuts, and
                // skip the cells wide characters cover: writing one there
                // would erase the character's right half.
                let mut x = old.at.0;
                if x > 0 && cell_width(buf, x - 1, y) == 2 {
                    x -= 1;
                }
                while x < old.at.0 + old.size.0 {
                    let Some(c) = buf.cell(Position::new(x, y)) else {
                        break;
                    };
                    cursor_to(out, (x, y));
                    write_cell(out, c);
                    x += cell_width(buf, x, y).max(1);
                }
            }
        }
        for shown in &now {
            cursor_to(out, shown.at);
            out.extend_from_slice(&shown.bytes);
        }
        self.sixel_shown = now;
    }
}

/// How many columns the frame's cell at (`x`, `y`) takes.
fn cell_width(buf: &Buffer, x: u16, y: u16) -> u16 {
    use unicode_width::UnicodeWidthStr;
    buf.cell(Position::new(x, y))
        .map_or(1, |c| c.symbol().width() as u16)
}

fn cursor_to(out: &mut Vec<u8>, (x, y): (u16, u16)) {
    out.extend_from_slice(format!("\x1b[{};{}H", u32::from(y) + 1, u32::from(x) + 1).as_bytes());
}

/// A cell as escape codes: its attributes, then its symbol.
fn write_cell(out: &mut Vec<u8>, cell: &Cell) {
    let mut sgr = vec!["0".to_string()];
    let m = cell.modifier;
    for (flag, code) in [
        (Modifier::BOLD, "1"),
        (Modifier::DIM, "2"),
        (Modifier::ITALIC, "3"),
        (Modifier::UNDERLINED, "4"),
        (Modifier::REVERSED, "7"),
        (Modifier::CROSSED_OUT, "9"),
    ] {
        if m.contains(flag) {
            sgr.push(code.to_string());
        }
    }
    for (color, base) in [(cell.fg, 30u8), (cell.bg, 40u8)] {
        let code = match color {
            Color::Reset => continue,
            Color::Rgb(r, g, b) => format!("{};2;{r};{g};{b}", base + 8),
            Color::Indexed(i) => format!("{};5;{i}", base + 8),
            named => {
                let (n, bright) = match named {
                    Color::Black => (0, false),
                    Color::Red => (1, false),
                    Color::Green => (2, false),
                    Color::Yellow => (3, false),
                    Color::Blue => (4, false),
                    Color::Magenta => (5, false),
                    Color::Cyan => (6, false),
                    Color::Gray => (7, false),
                    Color::DarkGray => (0, true),
                    Color::LightRed => (1, true),
                    Color::LightGreen => (2, true),
                    Color::LightYellow => (3, true),
                    Color::LightBlue => (4, true),
                    Color::LightMagenta => (5, true),
                    Color::LightCyan => (6, true),
                    _ => (7, true),
                };
                format!("{}", base + n + if bright { 60 } else { 0 })
            }
        };
        sgr.push(code);
    }
    out.extend_from_slice(format!("\x1b[{}m", sgr.join(";")).as_bytes());
    out.extend_from_slice(cell.symbol().as_bytes());
}

/// The editor's side of terminal images: choosing how they are drawn, and
/// handing the frame's image output to whatever writes to the terminal.
impl crate::app::Editor {
    /// The outer terminal's graphics as the terminals see it: set how their
    /// programs' images are drawn and the cell size in pixels here.
    pub fn graphics_host(&self) -> &crate::services::terminal::GraphicsHost {
        &self.graphics_host
    }

    /// Frames go to an outer terminal whose environment `get_env` reads:
    /// choose how terminal programs' images are drawn on it, from that and
    /// what the terminal answered to the graphics query
    /// ([`Self::terminal_graphics_reply`]). A frontend that never calls this
    /// (the GUI, the web UI) draws them as half blocks.
    pub fn configure_terminal_graphics(&mut self, get_env: impl Fn(&str) -> Option<String>) {
        self.outer_terminal_graphics = true;
        self.outer_terminal_env = crate::services::terminal::graphics::HOST_ENV_VARS
            .iter()
            .filter_map(|&name| get_env(name).map(|value| (name, value)))
            .collect();
        self.detect_terminal_graphics();
    }

    /// [`Self::configure_terminal_graphics`] for a session's client, whose
    /// own terminal answered the graphics query (`probe`): a session's
    /// clients each have their own terminal, and the one in use decides.
    pub fn configure_client_terminal_graphics(
        &mut self,
        get_env: impl Fn(&str) -> Option<String>,
        probe: crate::services::terminal::GraphicsProbe,
    ) {
        self.graphics_probe = probe;
        self.configure_terminal_graphics(get_env);
    }

    /// Choose how images are drawn on the outer terminal from its environment
    /// and its answer to the graphics query.
    fn detect_terminal_graphics(&mut self) {
        let env = &self.outer_terminal_env;
        let detected = crate::services::terminal::GraphicsBackend::detect_probed(
            |name| env.iter().find(|(n, _)| *n == name).map(|(_, v)| v.clone()),
            self.graphics_probe.answer(),
        );
        if self.graphics_host.set_detected_backend(detected) {
            tracing::info!("Terminal graphics detected: {detected:?}");
        }
        self.apply_terminal_graphics_setting();
    }

    /// The outer terminal answered part of the graphics query sent when the
    /// editor took the screen (`GRAPHICS_QUERY`): a kitty graphics reply,
    /// or its device attributes, which end the answer. Where its environment
    /// left it unsure, images are drawn as the answer says from the next
    /// frame.
    pub fn terminal_graphics_reply(&mut self, event: &fresh_input_parser::Event) {
        use fresh_input_parser::Event as Ev;
        match event {
            Ev::KittyGraphics(reply) => self.graphics_probe.kitty_reply(reply.id, reply.ok),
            Ev::DeviceAttributes(attributes)
                if self.graphics_probe.device_attributes(attributes) =>
            {
                tracing::info!(
                    "Terminal answered the graphics query: {:?}",
                    self.graphics_probe.answer()
                );
                if self.outer_terminal_graphics {
                    self.detect_terminal_graphics();
                }
            }
            _ => {}
        }
    }

    /// Fire `terminal_graphics_changed` when whether pictures are drawn in
    /// pixels changed since plugins were last told: a plugin that chose how
    /// to draw by it (a formula as a picture or as text) draws again.
    pub(crate) fn tell_plugins_terminal_graphics(&mut self) {
        let pixels = self.active_window().resources.graphics_host.draws_pixels();
        if pixels == self.plugins_told_draws_pixels {
            return;
        }
        self.plugins_told_draws_pixels = pixels;
        #[cfg(feature = "plugins")]
        {
            if !self.plugin_manager.read().unwrap().is_active() {
                return;
            }
            self.update_plugin_state_snapshot();
            self.plugin_manager.read().unwrap().run_hook(
                "terminal_graphics_changed",
                crate::services::plugins::hooks::HookArgs::TerminalGraphicsChanged {},
            );
        }
    }

    /// Frames are drawn into a window that paints images itself (the GUI),
    /// with cells `cell_w` × `cell_h` pixels: terminal programs' images (and
    /// buffer pictures) are handed to it as pixels each frame
    /// (`ImageCompositor::frontend_pieces`) instead of drawn as half blocks.
    /// Call again when the cell size changes.
    pub fn configure_frontend_graphics(&mut self, cell_w: u16, cell_h: u16) {
        self.frontend_graphics = true;
        self.graphics_host.set_cell_size(cell_w, cell_h);
        self.apply_terminal_graphics_setting();
    }

    /// Apply the `terminal` image settings (`graphics` over what was
    /// detected, `kitty_graphics`, `advertise_image_support`). Run every
    /// frame, so a changed setting takes effect at once.
    pub(crate) fn apply_terminal_graphics_setting(&self) {
        use crate::config::TerminalGraphics as T;
        use crate::config::TerminalImageAdvertising as A;
        use crate::services::terminal::{GraphicsBackend as B, ImageAdvertising};
        let terminal = &self.config.terminal;
        let choice = match terminal.graphics {
            // The window draws pixels itself: any real-image choice means
            // that; half blocks stay half blocks.
            T::HalfBlocks if self.frontend_graphics => Some(B::HalfBlocks),
            _ if self.frontend_graphics => Some(B::Frontend),
            // Nothing would send images anywhere: draw them in the cells.
            _ if !self.outer_terminal_graphics => Some(B::HalfBlocks),
            T::Auto => None,
            T::Kitty => Some(B::Kitty),
            T::Sixel => Some(B::Sixel),
            T::HalfBlocks => Some(B::HalfBlocks),
        };
        self.graphics_host.choose_backend(choice);
        self.graphics_host.set_enabled(terminal.kitty_graphics);
        self.graphics_host
            .set_advertising(match terminal.advertise_image_support {
                A::Auto => ImageAdvertising::Auto,
                A::Always => ImageAdvertising::Always,
                A::Never => ImageAdvertising::Never,
            });
    }

    /// The image output of the frames drawn since the last call: write it to
    /// the outer terminal right after the frame's cells.
    pub fn take_graphics_output(&mut self) -> Vec<u8> {
        std::mem::take(&mut self.graphics_output)
    }

    /// The outer terminal was cleared (a full redraw, a newly attached
    /// client): the next frame sends every image again.
    pub fn reset_terminal_images(&mut self) {
        self.terminal_images.reset();
    }

    /// Delete what the terminals' programs put on the outer terminal, for
    /// when Fresh lets go of it.
    pub fn terminal_images_teardown(&mut self) -> Vec<u8> {
        self.graphics_output.clear();
        self.terminal_images.teardown()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::services::terminal::GraphicsBackend;

    fn image(w: u32, h: u32) -> Arc<ImageData> {
        let bytes: Vec<u8> = std::iter::repeat_n([200, 200, 200, 255], (w * h) as usize)
            .flatten()
            .collect();
        Arc::new(ImageData::new(32, w, h, bytes))
    }

    fn draw(image: Arc<ImageData>, at: (i32, i32), grid: (u16, u16)) -> ImageDraw {
        let src = [0, 0, image.width, image.height];
        ImageDraw {
            image,
            placement: 1,
            grid,
            src,
            part: [0, 0, grid.0, grid.1],
            at,
            z: 0,
            offset: (0, 0),
            fit: Fit::Stretch,
            placeholder: false,
            laid_out_cell: (10, 20),
        }
    }

    fn host(backend: GraphicsBackend) -> GraphicsHost {
        let host = GraphicsHost::new();
        host.set_backend(backend);
        host.set_cell_size(10, 20);
        host.number_kitty_images_from(1);
        host
    }

    /// Paint one 4×2-cell image at (2, 1) in a 20×6 frame, then run the
    /// compositor after `cover` paints over the frame.
    fn frame(
        host: &GraphicsHost,
        comp: &mut ImageCompositor,
        img: &Arc<ImageData>,
        cover: impl Fn(&mut Buffer),
    ) -> String {
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        let pane = Rect::new(2, 1, 10, 4);
        paint_pane_images(
            &mut buf,
            pane,
            vec![draw(img.clone(), (0, 0), (4, 2))],
            host,
            true,
            None,
        );
        cover(&mut buf);
        comp.collect(&buf, host);
        String::from_utf8_lossy(&comp.finish_frame(&buf, host)).into_owned()
    }

    /// A reversed cell is drawn in its foreground color.
    #[test]
    fn a_reversed_cells_background_is_its_foreground() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 2, 1));
        buf[(0, 0)].set_bg(Color::Blue).set_fg(Color::Red);
        buf[(1, 0)]
            .set_bg(Color::Blue)
            .set_fg(Color::Red)
            .modifier
            .insert(Modifier::REVERSED);
        let under = cell_backgrounds(&buf, &draw(image(20, 20), (0, 0), (2, 1)));
        assert_eq!(under, vec![Color::Blue, Color::Red]);
    }

    /// Pieces a frontend draws itself: nothing is written for a terminal,
    /// and the frame's uncovered pieces are kept for it, in frame cells.
    #[test]
    fn a_frontend_gets_the_uncovered_pieces_and_no_bytes() {
        let host = host(GraphicsBackend::Frontend);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        assert_eq!(frame(&host, &mut comp, &img, |_| {}), "");
        let pieces = comp.frontend_pieces();
        assert_eq!(pieces.len(), 1);
        let (piece, under) = &pieces[0];
        assert_eq!((piece.at, piece.part), ((2, 1), [0, 0, 4, 2]));
        assert_eq!(*under, None, "over text: no background to match");

        // A popup over one cell of it: the pieces leave that cell out.
        assert_eq!(
            frame(&host, &mut comp, &img, |buf| {
                buf[(3, 1)].set_symbol("#");
            }),
            ""
        );
        let cells: Vec<(i32, i32)> = comp
            .frontend_pieces()
            .iter()
            .flat_map(|(d, _)| {
                let [_, _, cols, rows] = d.part;
                let at = d.at;
                (0..i32::from(rows))
                    .flat_map(move |r| (0..i32::from(cols)).map(move |c| (at.0 + c, at.1 + r)))
            })
            .collect();
        assert_eq!(cells.len(), 7, "{cells:?}");
        assert!(!cells.contains(&(3, 1)));
    }

    /// Under text, a piece goes with the background of each of its cells,
    /// for the frontend to draw the image over them and under the text.
    #[test]
    fn an_image_under_text_carries_its_cells_backgrounds() {
        let host = host(GraphicsBackend::Frontend);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        let pane_bg = Color::Rgb(10, 20, 30);
        for y in 1..3 {
            for x in 2..6 {
                buf[(x, y)].set_bg(pane_bg);
            }
        }
        buf[(2, 1)].set_symbol("$").set_bg(Color::Rgb(200, 0, 0));
        let mut d = draw(img.clone(), (0, 0), (4, 2));
        d.z = -1;
        paint_pane_images(&mut buf, Rect::new(2, 1, 10, 4), vec![d], &host, true, None);
        comp.collect(&buf, &host);
        assert!(comp.finish_frame(&buf, &host).is_empty());
        let red = Color::Rgb(200, 0, 0);
        assert_eq!(
            comp.frontend_pieces()[0].1,
            Some(vec![
                red, pane_bg, pane_bg, pane_bg, pane_bg, pane_bg, pane_bg, pane_bg
            ])
        );
        // Over text: none.
        let mut over = draw(img.clone(), (0, 0), (4, 2));
        over.z = 0;
        host.take_painted();
        paint_pane_images(
            &mut buf,
            Rect::new(2, 1, 10, 4),
            vec![over],
            &host,
            true,
            None,
        );
        comp.collect(&buf, &host);
        assert!(comp.finish_frame(&buf, &host).is_empty());
        assert_eq!(comp.frontend_pieces()[0].1, None);
    }

    /// Leaving the frontend backend lets go of the pieces it was handed.
    #[test]
    fn leaving_the_frontend_backend_drops_its_pieces() {
        let host = host(GraphicsBackend::Frontend);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        frame(&host, &mut comp, &img, |_| {});
        assert_eq!(comp.frontend_pieces().len(), 1);
        host.set_backend(GraphicsBackend::HalfBlocks);
        frame(&host, &mut comp, &img, |_| {});
        assert!(comp.frontend_pieces().is_empty());
    }

    #[test]
    fn kitty_sends_the_image_once_and_places_it_where_the_pane_put_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(4, 4);
        let first = frame(&host, &mut comp, &img, |_| {});
        assert!(
            first.starts_with("\x1b7\x1b_Ga=t,q=2,i=1,t=d,f=32,s=4,v=4,o=z;"),
            "{first}"
        );
        assert!(
            first.contains(
                "\x1b[2;3H\x1b_Ga=p,q=2,C=1,i=1,c=4,r=2,x=0,y=0,w=4,h=4,p=16777217\x1b\\"
            ),
            "{first}"
        );
        // Nothing changed: nothing sent.
        assert_eq!(frame(&host, &mut comp, &img, |_| {}), "");
        // Dropped by its terminal: the placement and the image go.
        drop(img);
        let buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        comp.collect(&buf, &host);
        let last = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert!(last.contains("a=d,d=i,i=1,p=16777217,q=2"), "{last}");
        assert!(last.contains("a=d,d=I,i=1,q=2"), "{last}");
    }

    /// When the test's slides started: one instant, so a slide is the same
    /// effect from frame to frame.
    fn slide_start() -> std::time::Instant {
        static AT: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
        *AT.get_or_init(std::time::Instant::now)
    }

    /// A frame where the pane at (2, 1, 10, 4) shows the 4×2 image at its
    /// top-left (or, without `img`, shows nothing), and then the frame's
    /// animations moved cells as `motions` say, each over its area.
    fn animated_frame(
        host: &GraphicsHost,
        comp: &mut ImageCompositor,
        img: Option<&Arc<ImageData>>,
        motions: &[(Rect, CellMotion)],
    ) -> String {
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        let pane = Rect::new(2, 1, 10, 4);
        let draws = img.map(|img| vec![draw(img.clone(), (0, 0), (4, 2))]);
        paint_pane_images(&mut buf, pane, draws.unwrap_or_default(), host, true, None);
        comp.collect(&buf, host);
        let motions: Vec<AreaMotion> = motions
            .iter()
            .map(|&(area, motion)| AreaMotion {
                id: crate::view::animation::AnimationId::from_raw(7),
                area,
                started: slide_start(),
                motion,
            })
            .collect();
        let sixel = host.backend() == GraphicsBackend::Sixel;
        comp.follow_motions(&motions, buf.area, sixel);
        String::from_utf8_lossy(&comp.finish_frame(&buf, host)).into_owned()
    }

    /// [`animated_frame`] with at most one motion, over the pane.
    fn moved_frame(
        host: &GraphicsHost,
        comp: &mut ImageCompositor,
        img: Option<&Arc<ImageData>>,
        motion: Option<CellMotion>,
    ) -> String {
        let pane = Rect::new(2, 1, 10, 4);
        let motions: Vec<_> = motion.map(|m| (pane, m)).into_iter().collect();
        animated_frame(host, comp, img, &motions)
    }

    fn slide(incoming: (i32, i32), outgoing: Option<(i32, i32)>) -> Option<CellMotion> {
        Some(CellMotion::Shift { incoming, outgoing })
    }

    /// A slide over the 10-column pane: the incoming content `left` columns
    /// from home, the outgoing one pushed ahead of it.
    fn push(left: i32) -> Option<CellMotion> {
        slide((left, 0), Some((left - 10, 0)))
    }

    #[test]
    fn a_slide_moves_the_image_with_its_pane_and_cuts_it_to_the_pane() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        // Sliding in from the right, 7 columns to go: three of its four
        // columns are in the pane.
        let out = moved_frame(&host, &mut comp, Some(&img), slide((7, 0), None));
        assert!(out.contains("\x1b[2;10H"), "{out}");
        assert!(out.contains(",c=3,r=2,"), "{out}");
        // Arrived.
        let out = moved_frame(&host, &mut comp, Some(&img), slide((0, 0), None));
        assert!(out.contains("\x1b[2;3H"), "{out}");
        // Another tab slides in and pushes it out to the left: what was on
        // screen goes with the outgoing content, two columns gone — moved,
        // not deleted and placed again.
        let out = moved_frame(&host, &mut comp, None, push(8));
        assert!(out.contains("\x1b[2;3H"), "{out}");
        assert!(out.contains(",c=2,r=2,"), "{out}");
        assert!(!out.contains("a=d,d=i"), "{out}");
        // Further out: still the picture the slide began with, not what the
        // last frame showed (which was already cut).
        let out = moved_frame(&host, &mut comp, None, push(7));
        assert!(out.contains("\x1b[2;3H"), "{out}");
        assert!(out.contains(",c=1,r=2,"), "{out}");
        // Out of the pane.
        let out = moved_frame(&host, &mut comp, None, push(0));
        assert!(out.contains("a=d,d=i"), "{out}");
        // The slide is over: nothing comes back.
        assert_eq!(moved_frame(&host, &mut comp, None, None), "");
    }

    /// Under sixel an image is left out while a slide moves it, and drawn
    /// once it comes to rest: each frame would encode it afresh.
    #[test]
    fn under_sixel_a_sliding_image_waits_for_the_slide_to_end() {
        let host = host(GraphicsBackend::Sixel);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        let out = moved_frame(&host, &mut comp, Some(&img), slide((7, 0), None));
        assert!(!out.contains("\x1bP"), "{out}");
        let out = moved_frame(&host, &mut comp, Some(&img), slide((0, 0), None));
        assert!(out.contains("\x1b[2;3H\x1bP"), "{out}");
        // Pushed out: gone at once, its cells written back.
        let out = moved_frame(&host, &mut comp, None, push(8));
        assert!(!out.contains("\x1bP"), "{out}");
        assert!(out.contains("\x1b[2;3H"), "{out}");
    }

    /// A slide over only part of an image moves that part; the rest stays
    /// where its cells are.
    #[test]
    fn a_slide_over_part_of_an_image_leaves_the_rest_in_place() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        // The slide covers the image's first row (screen row 1) only.
        let top = Rect::new(0, 0, 20, 2);
        let shift = CellMotion::Shift {
            incoming: (5, 0),
            outgoing: None,
        };
        let out = animated_frame(&host, &mut comp, Some(&img), &[(top, shift)]);
        assert!(out.contains("\x1b[3;3H"), "the second row in place: {out}");
        assert!(out.contains("\x1b[2;8H"), "the first row moved: {out}");
    }

    /// A later effect moves what an earlier one pushed out: the wave over a
    /// slide leaves out the outgoing image too.
    #[test]
    fn the_wave_over_a_slide_leaves_out_what_the_slide_pushes_out() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        moved_frame(&host, &mut comp, Some(&img), None);
        let pane = Rect::new(2, 1, 10, 4);
        let out = animated_frame(
            &host,
            &mut comp,
            None,
            &[
                (pane, push(8).unwrap()),
                (Rect::new(0, 0, 20, 6), CellMotion::Scatter),
            ],
        );
        assert!(out.contains("a=d,d=i"), "{out}");
        assert!(!out.contains("a=p"), "{out}");
    }

    /// An effect's area left over from a bigger screen: what it moves is
    /// cut to the screen.
    #[test]
    fn a_slide_area_past_the_screen_is_cut_to_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        let wide = Rect::new(0, 0, 40, 6);
        let shift = CellMotion::Shift {
            incoming: (17, 0),
            outgoing: None,
        };
        let out = animated_frame(&host, &mut comp, Some(&img), &[(wide, shift)]);
        // At column 19, the screen's last: one column of it.
        assert!(out.contains("\x1b[2;20H"), "{out}");
        assert!(out.contains(",c=1,r=2,"), "{out}");
    }

    #[test]
    fn under_the_wave_the_image_is_left_out() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(4, 4);
        moved_frame(&host, &mut comp, Some(&img), None);
        let out = moved_frame(&host, &mut comp, Some(&img), Some(CellMotion::Scatter));
        assert!(out.contains("a=d,d=i"), "{out}");
        let out = moved_frame(&host, &mut comp, Some(&img), None);
        assert!(out.contains("\x1b[2;3H\x1b_Ga=p"), "{out}");
    }

    /// A frame where the 2×1-cell placement of a 20×20 px image, laid out
    /// at its own size with 10×20 px cells, is at (2, 1).
    fn natural_frame(host: &GraphicsHost, comp: &mut ImageCompositor) -> String {
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        let mut d = draw(image(20, 20), (0, 0), (2, 1));
        d.fit = Fit::Natural;
        paint_pane_images(&mut buf, Rect::new(2, 1, 10, 4), vec![d], host, true, None);
        comp.collect(&buf, host);
        String::from_utf8_lossy(&comp.finish_frame(&buf, host)).into_owned()
    }

    #[test]
    fn a_natural_size_image_keeps_its_cells_when_the_cell_size_changes() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        // The cell size it was laid out with: its own size, nothing more.
        let out = natural_frame(&host, &mut comp);
        assert!(out.contains("C=1,i=1,x=0,y=0,w=20,h=20,"), "{out}");
        // The outer terminal's font shrank: the outer kitty would draw it
        // at 20 px, over four cells. It is told its cells by one side (here
        // both bind: two columns are one row tall), keeping its aspect.
        host.set_cell_size(5, 10);
        comp.reset();
        let out = natural_frame(&host, &mut comp);
        assert!(out.contains("C=1,i=2,c=2,x=0,y=0,w=20,h=20,"), "{out}");
        // Back to the cell size it was laid out with: its own size again.
        host.set_cell_size(10, 20);
        let out = natural_frame(&host, &mut comp);
        assert!(out.contains("C=1,i=3,x=0,y=0,w=20,h=20,"), "{out}");
    }

    /// A layer that only recolors the cells it covers — the tab drop zone's
    /// wash — covers an image like any other.
    #[test]
    fn a_wash_that_only_changes_the_background_cuts_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(4, 4);
        let out = frame(&host, &mut comp, &img, |buf| {
            for x in 4..20 {
                for y in 0..6 {
                    buf[(x, y)].bg = Color::Rgb(0, 90, 200);
                }
            }
        });
        // Columns 2 and 3 are uncovered: the piece left of the wash.
        assert!(
            out.contains("\x1b[2;3H\x1b_Ga=p,q=2,C=1,i=1,c=2,r=2,"),
            "{out}"
        );
        assert!(!out.contains("c=4"), "{out}");
    }

    #[test]
    fn a_popup_over_part_of_an_image_cuts_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        // 4x4 px over 4x2 cells of 10x20 px: 10 screen px per image px.
        let img = image(4, 4);
        // Cover the image's right two columns (frame x 4..6) on its top row.
        let out = frame(&host, &mut comp, &img, |buf| {
            buf[(4, 1)].set_symbol("│");
            buf[(5, 1)].set_symbol("│");
        });
        // The top row's left half, then the whole bottom row.
        assert!(
            out.contains("\x1b[2;3H\x1b_Ga=p,q=2,C=1,i=1,c=2,r=1,x=0,y=0,w=2,h=2"),
            "{out}"
        );
        assert!(
            out.contains("\x1b[3;3H\x1b_Ga=p,q=2,C=1,i=1,c=4,r=1,x=0,y=2,w=4,h=2"),
            "{out}"
        );
    }

    /// A dialog's blank cell on the editor's background is the very cell
    /// the pane left under its picture: what the fold says it painted after
    /// the picture cuts it all the same.
    #[test]
    fn a_layer_that_paints_cells_like_the_panes_still_cuts_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(4, 4);
        // The right two columns (frame x 4..6), both rows, under a box
        // whose cells read exactly like the pane's.
        let out = frame(&host, &mut comp, &img, |_| {
            host.record_cover(Rect::new(4, 0, 10, 6));
        });
        assert!(
            out.contains("\x1b[2;3H\x1b_Ga=p,q=2,C=1,i=1,c=2,r=2,x=0,y=0,w=2,h=4"),
            "{out}"
        );
        assert!(!out.contains("c=4"), "{out}");
    }

    /// What was painted before the picture is under it.
    #[test]
    fn what_was_painted_before_the_picture_does_not_cut_it() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(4, 4);
        // Another pane's picture, then the box, then this one.
        let other = image(2, 2);
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        paint_pane_images(
            &mut buf,
            Rect::new(14, 0, 4, 2),
            vec![draw(other, (0, 0), (2, 1))],
            &host,
            true,
            None,
        );
        host.record_cover(Rect::new(0, 0, 12, 6));
        paint_pane_images(
            &mut buf,
            Rect::new(2, 1, 10, 4),
            vec![draw(img, (0, 0), (4, 2))],
            &host,
            true,
            None,
        );
        comp.collect(&buf, &host);
        let out = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert!(out.contains("c=4,r=2"), "{out}");
    }

    #[test]
    fn half_blocks_paint_into_the_cells() {
        let host = host(GraphicsBackend::HalfBlocks);
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        paint_pane_images(
            &mut buf,
            Rect::new(2, 1, 10, 4),
            vec![draw(image(40, 40), (0, 0), (4, 2))],
            &host,
            true,
            None,
        );
        assert_eq!(buf[(2, 1)].symbol(), "▀");
        assert_eq!(buf[(2, 1)].fg, Color::Rgb(200, 200, 200));
        assert_eq!(buf[(6, 1)].symbol(), " ");
        assert!(host.take_painted().is_empty());
    }

    #[test]
    fn sixel_redraws_when_cells_under_it_change_and_clears_what_it_leaves() {
        let host = host(GraphicsBackend::Sixel);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        let first = frame(&host, &mut comp, &img, |_| {});
        assert!(first.contains("\x1b[2;3H\x1bP0;1;0q"), "{first}");
        assert_eq!(frame(&host, &mut comp, &img, |_| {}), "");
        // Gone: its cells are written back.
        let buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        comp.collect(&buf, &host);
        let out = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert!(out.contains("\x1b[2;3H\x1b[0m "), "{out}");
        assert!(!out.contains("\x1bP"), "{out}");
    }

    #[test]
    fn a_placeholder_image_is_drawn_as_sixel_too() {
        let host = host(GraphicsBackend::Sixel);
        let mut comp = ImageCompositor::default();
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        let mut piece = draw(image(40, 40), (0, 0), (4, 2));
        piece.placeholder = true;
        paint_pane_images(
            &mut buf,
            Rect::new(2, 1, 10, 4),
            vec![piece],
            &host,
            true,
            None,
        );
        comp.collect(&buf, &host);
        let out = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert!(out.contains("\x1b[2;3H\x1bP0;1;0q"), "{out}");
    }

    #[test]
    fn a_resize_sends_everything_again() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        frame(&host, &mut comp, &img, |_| {});
        comp.area = Some(Rect::new(0, 0, 1, 1));
        let again = frame(&host, &mut comp, &img, |_| {});
        assert!(again.contains("a=t,"), "{again}");
    }

    /// A frame in which the panes showed nothing but hold `held`.
    fn held_frame(
        host: &GraphicsHost,
        comp: &mut ImageCompositor,
        held: &[Arc<ImageData>],
    ) -> String {
        let buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        host.record_held(held.to_vec());
        comp.collect(&buf, host);
        String::from_utf8_lossy(&comp.finish_frame(&buf, host)).into_owned()
    }

    #[test]
    fn held_images_are_sent_ahead_one_a_frame() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let pages = [image(4, 4), image(4, 4)];
        let first = held_frame(&host, &mut comp, &pages);
        assert_eq!(first.matches("a=t,").count(), 1, "{first}");
        assert!(first.contains("a=t,q=2,i=1,"), "{first}");
        assert!(!first.contains("a=p,"), "{first}");
        assert!(comp.wants_frame());
        let second = held_frame(&host, &mut comp, &pages);
        assert_eq!(second.matches("a=t,").count(), 1, "{second}");
        assert!(second.contains("a=t,q=2,i=2,"), "{second}");
        assert!(!comp.wants_frame());
        assert_eq!(held_frame(&host, &mut comp, &pages), "");
        // Shown later: placed, not sent again.
        let shown = frame(&host, &mut comp, &pages[0], |_| {});
        assert!(!shown.contains("a=t,"), "{shown}");
        assert!(shown.contains("a=p,q=2,C=1,i=1,"), "{shown}");
        // Dropped by its terminal before it was ever shown: deleted.
        let [page, other] = pages;
        drop(other);
        let gone = held_frame(&host, &mut comp, &[page]);
        assert!(gone.contains("a=d,d=I,i=2,q=2"), "{gone}");
    }

    #[test]
    fn a_frame_that_sends_what_it_shows_sends_nothing_ahead() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let (shown, page) = (image(4, 4), image(4, 4));
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        paint_pane_images(
            &mut buf,
            Rect::new(2, 1, 10, 4),
            vec![draw(shown.clone(), (0, 0), (4, 2))],
            &host,
            true,
            None,
        );
        host.record_held(vec![shown.clone(), page.clone()]);
        comp.collect(&buf, &host);
        let out = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert_eq!(out.matches("a=t,").count(), 1, "{out}");
        assert!(comp.wants_frame());
        let next = held_frame(&host, &mut comp, &[shown, page]);
        assert_eq!(next.matches("a=t,").count(), 1, "{next}");
        assert!(next.contains("a=t,q=2,i=2,"), "{next}");
    }

    #[test]
    fn a_large_image_goes_ahead_once_its_compressed_copy_is_made() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        // 4 MiB of raw pixels: compressed on a thread of its own, which the
        // frame starts (nothing started it when the image arrived, as when
        // it arrived under another backend).
        let big = image(1024, 1024);
        assert!(!big.compressed_ready());
        let first = held_frame(&host, &mut comp, std::slice::from_ref(&big));
        assert_eq!(first, "", "not compressed in the frame");
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
        while !big.compressed_ready() {
            assert!(
                std::time::Instant::now() < deadline,
                "no compression was started"
            );
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        assert!(comp.wants_frame(), "ready, so a frame is asked for");
        let next = held_frame(&host, &mut comp, std::slice::from_ref(&big));
        assert!(next.contains("a=t,q=2,i=1,"), "{next}");
        assert!(!comp.wants_frame());
    }

    #[test]
    fn only_what_fits_the_budget_goes_ahead() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        // A PNG's size is what it says, so these weigh what their pixels
        // would on the outer kitty without being made here.
        let png = |side: u32| Arc::new(ImageData::new(100, side, side, b"\x89PNG".to_vec()));
        let huge = png(8192); // 256 MiB: never fits
        let (big, other) = (png(5000), png(5000)); // ~95 MiB each: one fits
        let page = image(4, 4);
        let held = [huge, big, other, page];
        let mut sent = String::new();
        for _ in 0..6 {
            sent.push_str(&held_frame(&host, &mut comp, &held));
        }
        assert!(!comp.wants_frame());
        assert_eq!(sent.matches("a=t,").count(), 2, "{sent}");
        assert!(sent.contains("f=100"), "one of the 95 MiB images: {sent}");
        assert!(sent.contains("f=32"), "the page: {sent}");
    }

    /// Timing harness, not a check: the occlusion bookkeeping for a page-sized
    /// image. `cargo test -p fresh-editor --lib occlusion_timing -- --ignored --nocapture`
    #[test]
    #[ignore]
    fn occlusion_timing() {
        let host = host(GraphicsBackend::Kitty);
        let mut comp = ImageCompositor::default();
        let img = image(1197, 720);
        let rounds = 500;
        let start = std::time::Instant::now();
        for _ in 0..rounds {
            let mut buf = Buffer::empty(Rect::new(0, 0, 140, 45));
            paint_pane_images(
                &mut buf,
                Rect::new(0, 1, 133, 40),
                vec![draw(img.clone(), (0, 0), (133, 40))],
                &host,
                true,
                None,
            );
            comp.collect(&buf, &host);
            comp.finish_frame(&buf, &host);
        }
        println!(
            "occlusion for a 133x40-cell image: {:?} per frame",
            start.elapsed() / rounds
        );
    }

    #[test]
    fn only_an_outer_kitty_is_sent_images_ahead() {
        for backend in [GraphicsBackend::Sixel, GraphicsBackend::HalfBlocks] {
            let host = host(backend);
            host.record_held(vec![image(4, 4)]);
            assert!(host.take_held().is_empty(), "{backend:?}");
        }
    }
    #[test]
    fn sixel_cleanup_leaves_wide_characters_whole() {
        let host = host(GraphicsBackend::Sixel);
        let mut comp = ImageCompositor::default();
        let img = image(40, 40);
        frame(&host, &mut comp, &img, |_| {});
        // The image is gone and a wide character sits where it was.
        let mut buf = Buffer::empty(Rect::new(0, 0, 20, 6));
        buf.set_string(2, 1, "中", ratatui::style::Style::default());
        comp.collect(&buf, &host);
        let out = String::from_utf8_lossy(&comp.finish_frame(&buf, &host)).into_owned();
        assert!(out.contains("\x1b[2;3H\x1b[0m中\x1b[2;5H"), "{out}");
        assert!(!out.contains("\x1b[2;4H"), "{out}");
    }
}
