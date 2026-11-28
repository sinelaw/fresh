//! Kitty graphics protocol for the embedded terminal.
//!
//! The emulator we embed (`alacritty_terminal` / `vte`) parses APC strings
//! (`ESC _ … ESC \`) and throws them away, so a program in a Fresh terminal
//! that draws pictures with the kitty graphics protocol
//! (`ESC _ G <control> ; <payload> ESC \`) gets nothing: no image and no
//! reply to its support query.
//!
//! This module is the terminal's side of the protocol. The editor's side —
//! putting the pictures on the screen Fresh itself runs in — is
//! `app::terminal_images`.
//!
//! # How a placement stays put
//!
//! [`InterceptScanner`] takes graphics commands out of the PTY stream before
//! the emulator sees it, in order with everything else, and
//! [`KittyGraphics`] runs them: it keeps the program's images and their
//! placements, answers queries, and moves the cursor past a placed image as
//! the protocol says.
//!
//! A placement covers a rectangle of cells, and the program's output then
//! scrolls it, inserts and deletes lines around it, sets scroll regions,
//! switches screens and resizes the window — all of which the emulator does
//! to its grid and none of which it reports. So the placement is anchored
//! *in* the grid: every cell it covers gets a marker (see [`marker_chars`]),
//! a run of private-use code points appended to the cell's zero-width
//! characters. The emulator carries a cell's zero-width characters wherever
//! it moves the cell, so finding the markers on screen when a frame is drawn
//! ([`KittyGraphics::draws`]) finds the placement exactly where the text
//! around it went. Any surviving marker locates the whole placement, so text
//! written over part of an image leaves it standing, as in kitty; clearing all
//! of its cells removes it, as clearing the screen does in kitty.
//!
//! Programs that write Unicode placeholders themselves (`U=1`, the protocol's
//! mode for multiplexers) need no markers: the placeholder cells name their
//! image and their piece of it.
//!
//! # Related queries
//!
//! Image programs size their output in pixels, so the PTY reports the pixel
//! size of its text area (`TIOCGWINSZ`), and `CSI 14 t` / `CSI 16 t` (text
//! area and cell size in pixels) are answered here — alacritty leaves the
//! first to its embedder and does not know the second.

use base64::Engine as _;
use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicU32, AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

/// The Unicode placeholder character for kitty graphics.
pub const PLACEHOLDER: char = '\u{10EEEE}';

/// Row/column diacritics, from kitty's `rowcolumn-diacritics.txt`: the
/// diacritic at index `n` on a placeholder cell means row (or column) `n`.
const DIACRITICS: [u32; 297] = [
    0x0305, 0x030D, 0x030E, 0x0310, 0x0312, 0x033D, 0x033E, 0x033F, 0x0346, 0x034A, 0x034B, 0x034C,
    0x0350, 0x0351, 0x0352, 0x0357, 0x035B, 0x0363, 0x0364, 0x0365, 0x0366, 0x0367, 0x0368, 0x0369,
    0x036A, 0x036B, 0x036C, 0x036D, 0x036E, 0x036F, 0x0483, 0x0484, 0x0485, 0x0486, 0x0487, 0x0592,
    0x0593, 0x0594, 0x0595, 0x0597, 0x0598, 0x0599, 0x059C, 0x059D, 0x059E, 0x059F, 0x05A0, 0x05A1,
    0x05A8, 0x05A9, 0x05AB, 0x05AC, 0x05AF, 0x05C4, 0x0610, 0x0611, 0x0612, 0x0613, 0x0614, 0x0615,
    0x0616, 0x0617, 0x0657, 0x0658, 0x0659, 0x065A, 0x065B, 0x065D, 0x065E, 0x06D6, 0x06D7, 0x06D8,
    0x06D9, 0x06DA, 0x06DB, 0x06DC, 0x06DF, 0x06E0, 0x06E1, 0x06E2, 0x06E4, 0x06E7, 0x06E8, 0x06EB,
    0x06EC, 0x0730, 0x0732, 0x0733, 0x0735, 0x0736, 0x073A, 0x073D, 0x073F, 0x0740, 0x0741, 0x0743,
    0x0745, 0x0747, 0x0749, 0x074A, 0x07EB, 0x07EC, 0x07ED, 0x07EE, 0x07EF, 0x07F0, 0x07F1, 0x07F3,
    0x0816, 0x0817, 0x0818, 0x0819, 0x081B, 0x081C, 0x081D, 0x081E, 0x081F, 0x0820, 0x0821, 0x0822,
    0x0823, 0x0825, 0x0826, 0x0827, 0x0829, 0x082A, 0x082B, 0x082C, 0x082D, 0x0951, 0x0953, 0x0954,
    0x0F82, 0x0F83, 0x0F86, 0x0F87, 0x135D, 0x135E, 0x135F, 0x17DD, 0x193A, 0x1A17, 0x1A75, 0x1A76,
    0x1A77, 0x1A78, 0x1A79, 0x1A7A, 0x1A7B, 0x1A7C, 0x1B6B, 0x1B6D, 0x1B6E, 0x1B6F, 0x1B70, 0x1B71,
    0x1B72, 0x1B73, 0x1CD0, 0x1CD1, 0x1CD2, 0x1CDA, 0x1CDB, 0x1CE0, 0x1DC0, 0x1DC1, 0x1DC3, 0x1DC4,
    0x1DC5, 0x1DC6, 0x1DC7, 0x1DC8, 0x1DC9, 0x1DCB, 0x1DCC, 0x1DD1, 0x1DD2, 0x1DD3, 0x1DD4, 0x1DD5,
    0x1DD6, 0x1DD7, 0x1DD8, 0x1DD9, 0x1DDA, 0x1DDB, 0x1DDC, 0x1DDD, 0x1DDE, 0x1DDF, 0x1DE0, 0x1DE1,
    0x1DE2, 0x1DE3, 0x1DE4, 0x1DE5, 0x1DE6, 0x1DFE, 0x20D0, 0x20D1, 0x20D4, 0x20D5, 0x20D6, 0x20D7,
    0x20DB, 0x20DC, 0x20E1, 0x20E7, 0x20E9, 0x20F0, 0x2CEF, 0x2CF0, 0x2CF1, 0x2DE0, 0x2DE1, 0x2DE2,
    0x2DE3, 0x2DE4, 0x2DE5, 0x2DE6, 0x2DE7, 0x2DE8, 0x2DE9, 0x2DEA, 0x2DEB, 0x2DEC, 0x2DED, 0x2DEE,
    0x2DEF, 0x2DF0, 0x2DF1, 0x2DF2, 0x2DF3, 0x2DF4, 0x2DF5, 0x2DF6, 0x2DF7, 0x2DF8, 0x2DF9, 0x2DFA,
    0x2DFB, 0x2DFC, 0x2DFD, 0x2DFE, 0x2DFF, 0xA66F, 0xA67C, 0xA67D, 0xA6F0, 0xA6F1, 0xA8E0, 0xA8E1,
    0xA8E2, 0xA8E3, 0xA8E4, 0xA8E5, 0xA8E6, 0xA8E7, 0xA8E8, 0xA8E9, 0xA8EA, 0xA8EB, 0xA8EC, 0xA8ED,
    0xA8EE, 0xA8EF, 0xA8F0, 0xA8F1, 0xAAB0, 0xAAB2, 0xAAB3, 0xAAB7, 0xAAB8, 0xAABE, 0xAABF, 0xAAC1,
    0xFE20, 0xFE21, 0xFE22, 0xFE23, 0xFE24, 0xFE25, 0xFE26, 0x10A0F, 0x10A38, 0x1D185, 0x1D186,
    0x1D187, 0x1D188, 0x1D189, 0x1D1AA, 0x1D1AB, 0x1D1AC, 0x1D1AD, 0x1D242, 0x1D243, 0x1D244,
];

/// The diacritic that encodes `index` (a row, a column, or an id's top byte).
pub fn diacritic(index: usize) -> Option<char> {
    DIACRITICS.get(index).and_then(|&cp| char::from_u32(cp))
}

/// The index a diacritic encodes, if it is one of the placeholder diacritics.
pub fn diacritic_index(c: char) -> Option<usize> {
    DIACRITICS.binary_search(&(c as u32)).ok()
}

/// Largest base64 payload one transmission may accumulate (chunks included).
/// Generous enough for a raw 4K RGBA frame (~44 MiB encoded).
const MAX_TRANSMISSION_BYTES: usize = 128 << 20;
/// Largest single APC string the scanner keeps. A conforming client sends
/// direct data in chunks of at most 4096 bytes; anything far larger is junk.
const MAX_APC_BYTES: usize = 1 << 20;
/// Largest file a `t=f` / `t=t` transmission may name.
const MAX_FILE_BYTES: u64 = 256 << 20;
/// Image data one terminal keeps. Past it, images nothing shows are dropped
/// first, oldest first (kitty's own default quota is 320 MB).
const MAX_STORED_BYTES: usize = 320 << 20;
/// The tallest or widest placement, in cells.
const MAX_PLACEMENT_CELLS: u32 = 1000;
/// Cell size assumed when the outer terminal did not report one.
pub const FALLBACK_CELL_PX: (u16, u16) = (10, 20);

// ---------------------------------------------------------------------------
// The outer terminal
// ---------------------------------------------------------------------------

/// How pictures from terminal programs reach the screen Fresh runs in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum GraphicsBackend {
    /// Graphics commands are ignored and unanswered, so programs fall back
    /// to text.
    Off = 0,
    /// Drawn into the cells with `▀` and two colors — coarse, but it works
    /// in any terminal and in Fresh's GUI and web frontends.
    HalfBlocks = 1,
    /// Sent to the outer terminal as sixel images.
    Sixel = 2,
    /// Sent to the outer terminal as kitty graphics placements.
    Kitty = 3,
}

impl GraphicsBackend {
    fn from_u8(v: u8) -> Self {
        match v {
            0 => Self::Off,
            2 => Self::Sixel,
            3 => Self::Kitty,
            _ => Self::HalfBlocks,
        }
    }

    /// A backend by name (`off`, `half_blocks`, `sixel`, `kitty`); `None` for
    /// `auto` or anything unknown.
    pub fn parse(name: &str) -> Option<Self> {
        match name.trim().to_ascii_lowercase().replace('-', "_").as_str() {
            "off" | "none" | "0" | "false" => Some(Self::Off),
            "half_blocks" | "halfblocks" | "blocks" => Some(Self::HalfBlocks),
            "sixel" => Some(Self::Sixel),
            "kitty" | "1" | "true" => Some(Self::Kitty),
            _ => None,
        }
    }

    /// The best backend for the terminal Fresh runs in, judged from its
    /// environment (`get` reads a variable). `FRESH_TERMINAL_GRAPHICS`
    /// overrides the guess.
    ///
    /// Kitty graphics for kitty, Ghostty and WezTerm; sixel for terminals
    /// known to draw it (foot, Windows Terminal, iTerm2, Konsole, mlterm,
    /// contour); half blocks otherwise — including inside tmux or screen,
    /// which sit between Fresh and whatever would draw and would misplace
    /// both kinds of image.
    pub fn detect(get: impl Fn(&str) -> Option<String>) -> Self {
        let var = |name: &str| get(name).filter(|v| !v.is_empty());
        if let Some(choice) = var("FRESH_TERMINAL_GRAPHICS").and_then(|v| Self::parse(&v)) {
            return choice;
        }
        if var("TMUX").is_some() || var("STY").is_some() {
            return Self::HalfBlocks;
        }
        let term = var("TERM").unwrap_or_default();
        let program = var("TERM_PROGRAM").unwrap_or_default().to_ascii_lowercase();
        if term == "xterm-kitty"
            || var("KITTY_WINDOW_ID").is_some()
            || term == "xterm-ghostty"
            || program == "ghostty"
            || program == "wezterm"
        {
            return Self::Kitty;
        }
        if term.starts_with("foot")
            || term.starts_with("mlterm")
            || term.starts_with("contour")
            || var("WT_SESSION").is_some()
            || var("KONSOLE_VERSION").is_some()
            || program == "iterm.app"
        {
            return Self::Sixel;
        }
        Self::HalfBlocks
    }
}

/// The environment variables [`GraphicsBackend::detect`] reads, for a
/// session client to forward to the daemon.
pub const HOST_ENV_VARS: &[&str] = &[
    "FRESH_TERMINAL_GRAPHICS",
    "TERM",
    "TERM_PROGRAM",
    "TMUX",
    "STY",
    "KITTY_WINDOW_ID",
    "WT_SESSION",
    "KONSOLE_VERSION",
];

/// The outer terminal as the embedded terminals see it: how pictures reach
/// it and its cell size in pixels. One per editor, cloned (it is an `Arc`)
/// into every terminal; the PTY reader threads read it, the UI thread sets it.
#[derive(Clone, Default)]
pub struct GraphicsHost {
    inner: Arc<HostInner>,
}

struct HostInner {
    backend: AtomicU8,
    /// Cell size in pixels, `width << 16 | height`; 0 when unknown.
    cell_px: AtomicU32,
    /// What the panes painted this frame for the outer terminal to draw.
    painted: Mutex<Vec<PaintedImage>>,
}

impl Default for HostInner {
    fn default() -> Self {
        Self {
            backend: AtomicU8::new(GraphicsBackend::HalfBlocks as u8),
            cell_px: AtomicU32::new(0),
            painted: Mutex::new(Vec::new()),
        }
    }
}

/// A piece of an image a pane painted this frame, for the outer terminal to
/// draw over the frame's cells.
#[derive(Debug, Clone)]
pub struct PaintedImage {
    /// With `at` in frame cells, clipped to the pane.
    pub draw: ImageDraw,
    /// A signature of each cell it covers (row by row) as the pane left it,
    /// so the frame can tell which of them something later painted over.
    pub snapshot: Vec<u64>,
}

impl std::fmt::Debug for GraphicsHost {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GraphicsHost")
            .field("backend", &self.backend())
            .field("cell_size", &self.cell_size())
            .finish()
    }
}

impl GraphicsHost {
    /// A host drawing with half blocks, which works anywhere, until told
    /// otherwise.
    pub fn new() -> Self {
        Self::default()
    }

    pub fn backend(&self) -> GraphicsBackend {
        GraphicsBackend::from_u8(self.inner.backend.load(Ordering::Relaxed))
    }

    pub fn set_backend(&self, backend: GraphicsBackend) {
        self.inner.backend.store(backend as u8, Ordering::Relaxed);
    }

    /// Whether programs may show images at all.
    pub fn accepts_images(&self) -> bool {
        self.backend() != GraphicsBackend::Off
    }

    /// The outer terminal's cell size in pixels, if it reported one.
    pub fn cell_size(&self) -> Option<(u16, u16)> {
        let v = self.inner.cell_px.load(Ordering::Relaxed);
        let (w, h) = ((v >> 16) as u16, v as u16);
        (w > 0 && h > 0).then_some((w, h))
    }

    /// The cell size to lay images out with: the reported one, or a typical
    /// one when the terminal didn't say.
    pub fn layout_cell_size(&self) -> (u16, u16) {
        self.cell_size().unwrap_or(FALLBACK_CELL_PX)
    }

    /// Record the outer terminal's cell size in pixels (0 = unknown).
    pub fn set_cell_size(&self, width: u16, height: u16) {
        let v = if width == 0 || height == 0 {
            0
        } else {
            (u32::from(width) << 16) | u32::from(height)
        };
        self.inner.cell_px.store(v, Ordering::Relaxed);
    }

    /// Note an image piece a pane painted this frame.
    pub fn record_painted(&self, painted: PaintedImage) {
        if let Ok(mut list) = self.inner.painted.lock() {
            list.push(painted);
        }
    }

    /// The image pieces the panes painted this frame.
    pub fn take_painted(&self) -> Vec<PaintedImage> {
        self.inner
            .painted
            .lock()
            .map(|mut list| std::mem::take(&mut *list))
            .unwrap_or_default()
    }

    /// Record the cell size from a whole window's size in cells and pixels;
    /// a size with no pixels (the terminal didn't report them) is ignored.
    pub fn set_cell_size_from_window(&self, cols: u16, rows: u16, px_w: u16, px_h: u16) {
        if cols == 0 || rows == 0 || px_w == 0 || px_h == 0 {
            return;
        }
        self.set_cell_size(px_w / cols, px_h / rows);
    }
}

// ---------------------------------------------------------------------------
// Images and what a frame draws of them
// ---------------------------------------------------------------------------

static NEXT_IMAGE_KEY: AtomicU64 = AtomicU64::new(1);

/// One image a program transmitted, as it sent it.
pub struct ImageData {
    key: u64,
    /// 24 (RGB), 32 (RGBA) or 100 (PNG).
    pub format: u32,
    /// The bytes are zlib-compressed (`o=z`).
    pub compressed: bool,
    /// Size in pixels.
    pub width: u32,
    pub height: u32,
    /// The data, base64-decoded but otherwise as sent.
    pub bytes: Vec<u8>,
    decoded: OnceLock<Option<Arc<Rgba>>>,
    /// Scaled renditions, for backends that draw the pixels themselves.
    pub(crate) renditions: Mutex<Vec<(RenditionKey, Arc<Vec<u8>>)>>,
}

/// What a scaled rendition was made for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct RenditionKey {
    pub kind: u8,
    pub grid: (u16, u16),
    pub src: [u32; 4],
    pub part: [u16; 4],
    pub cell: (u16, u16),
}

/// Decoded pixels, 4 bytes (RGBA) each.
pub struct Rgba {
    pub width: u32,
    pub height: u32,
    pub pixels: Vec<u8>,
}

impl std::fmt::Debug for ImageData {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ImageData")
            .field("key", &self.key)
            .field("format", &self.format)
            .field("size", &(self.width, self.height))
            .field("bytes", &self.bytes.len())
            .finish()
    }
}

impl ImageData {
    pub(crate) fn new(
        format: u32,
        compressed: bool,
        width: u32,
        height: u32,
        bytes: Vec<u8>,
    ) -> Self {
        Self {
            key: NEXT_IMAGE_KEY.fetch_add(1, Ordering::Relaxed),
            format,
            compressed,
            width,
            height,
            bytes,
            decoded: OnceLock::new(),
            renditions: Mutex::new(Vec::new()),
        }
    }

    /// Unique across the process: the identity an outer terminal knows this
    /// image by.
    pub fn key(&self) -> u64 {
        self.key
    }

    /// The pixels, decoded once on first use; `None` if they don't decode.
    pub fn decoded(&self) -> Option<Arc<Rgba>> {
        self.decoded
            .get_or_init(|| super::image_render::decode(self).map(Arc::new))
            .clone()
    }
}

/// A piece of a placement for a frame to draw: which part of the placement's
/// cell grid, at which cell of the terminal's screen.
#[derive(Debug, Clone)]
pub struct ImageDraw {
    pub image: Arc<ImageData>,
    /// Identifies the placement within its terminal, stable across frames.
    pub placement: u32,
    /// The placement's size in cells.
    pub grid: (u16, u16),
    /// The source rectangle of the image it shows, in pixels.
    pub src: [u32; 4],
    /// The part of the grid shown: first column, first row, columns, rows.
    pub part: [u16; 4],
    /// The screen cell (column, row) of the part's top-left; may lie off
    /// screen before [`Self::clip`].
    pub at: (i32, i32),
    /// Stacking: negative draws under text.
    pub z: i32,
    /// Pixel offset of the image within its first cell.
    pub offset: (u32, u32),
}

impl ImageDraw {
    /// The part that falls within a `cols` × `rows` screen, if any.
    pub fn clip(&self, cols: u16, rows: u16) -> Option<ImageDraw> {
        let [c0, r0, w, h] = self.part.map(i32::from);
        let (x, y) = self.at;
        let left = (-x).max(0);
        let top = (-y).max(0);
        let right = (x + w).min(i32::from(cols)) - x;
        let bottom = (y + h).min(i32::from(rows)) - y;
        if right <= left || bottom <= top {
            return None;
        }
        let mut out = self.clone();
        out.part = [
            (c0 + left) as u16,
            (r0 + top) as u16,
            (right - left) as u16,
            (bottom - top) as u16,
        ];
        out.at = (x + left, y + top);
        Some(out)
    }

    /// Whether this is the whole placement.
    pub fn is_whole(&self) -> bool {
        self.part == [0, 0, self.grid.0, self.grid.1]
    }

    /// The source rectangle (pixels) the part shows, with the image fitted
    /// into the placement's cells keeping its aspect ratio, from the top
    /// left. `None` when the part shows only the space beside the image.
    pub fn part_source(&self, cell: (u16, u16)) -> Option<[u32; 4]> {
        let [sx, sy, sw, sh] = self.src;
        if sw == 0 || sh == 0 {
            return None;
        }
        let (cw, ch) = (f64::from(cell.0), f64::from(cell.1));
        let scale = (f64::from(self.grid.0) * cw / f64::from(sw))
            .min(f64::from(self.grid.1) * ch / f64::from(sh));
        let [c0, r0, w, h] = self.part.map(f64::from);
        let x0 = (c0 * cw / scale).floor().min(f64::from(sw));
        let y0 = (r0 * ch / scale).floor().min(f64::from(sh));
        let x1 = ((c0 + w) * cw / scale).ceil().min(f64::from(sw));
        let y1 = ((r0 + h) * ch / scale).ceil().min(f64::from(sh));
        if x1 <= x0 || y1 <= y0 {
            return None;
        }
        Some([
            sx + x0 as u32,
            sy + y0 as u32,
            (x1 - x0) as u32,
            (y1 - y0) as u32,
        ])
    }
}

/// The source rectangle a command names, defaulting to the whole image.
fn source_rect(cmd: &Command, image: &ImageData) -> [u32; 4] {
    let x = cmd.x.min(image.width);
    let y = cmd.y.min(image.height);
    let w = if cmd.w == 0 {
        image.width - x
    } else {
        cmd.w.min(image.width - x)
    };
    let h = if cmd.h == 0 {
        image.height - y
    } else {
        cmd.h.min(image.height - y)
    };
    [x, y, w, h]
}

// ---------------------------------------------------------------------------
// Markers: where a placement is in the grid
// ---------------------------------------------------------------------------

/// Starts a placement marker among a cell's zero-width characters.
pub(crate) const MARK: char = '\u{FFFFD}';
/// Marker fields are 16-bit values offset into plane 16's private use area.
const MARK_BASE: u32 = 0x10_0000;

fn mark_value(v: u32) -> char {
    char::from_u32(MARK_BASE + (v & 0xFFFF)).unwrap_or(MARK)
}

/// The zero-width characters marking a cell as column `dx`, row `dy` of
/// placement `placement`.
pub(crate) fn marker_chars(placement: u32, dx: u16, dy: u16) -> [char; 5] {
    [
        MARK,
        mark_value(placement >> 16),
        mark_value(placement),
        mark_value(u32::from(dx)),
        mark_value(u32::from(dy)),
    ]
}

/// The (placement, column, row) a cell's zero-width characters mark it as.
pub(crate) fn parse_marker(zerowidth: &[char]) -> Option<(u32, u16, u16)> {
    let at = zerowidth.iter().position(|&c| c == MARK)?;
    let v: Vec<u32> = zerowidth
        .get(at + 1..at + 5)?
        .iter()
        .map(|&c| (c as u32).wrapping_sub(MARK_BASE))
        .collect();
    if v.iter().any(|&x| x > 0xFFFF) {
        return None;
    }
    Some(((v[0] << 16) | v[1], v[2] as u16, v[3] as u16))
}

/// A cell's zero-width characters without any marker: what is text.
pub(crate) fn without_marker(zerowidth: &[char]) -> &[char] {
    match zerowidth.iter().position(|&c| c == MARK) {
        Some(at) => &zerowidth[..at],
        None => zerowidth,
    }
}

/// A placeholder cell's image and placement ids (from its colors) and its
/// row, column and id-top-byte diacritics, as written; see
/// [`KittyGraphics::draws`] for how missing ones are inferred.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct PlaceholderCell {
    pub col: u16,
    pub row: u16,
    pub image: u32,
    pub placement: u32,
    pub marks: [Option<u16>; 3],
}

// ---------------------------------------------------------------------------
// Encoding for the outer terminal
// ---------------------------------------------------------------------------

/// One graphics command for an outer kitty terminal: control data plus a
/// base64 payload, split into chunks of at most 4096 bytes.
pub fn kitty_command(control: &str, payload: &[u8]) -> Vec<u8> {
    const CHUNK: usize = 4096;
    let mut out = Vec::with_capacity(payload.len() + 64);
    if payload.len() <= CHUNK {
        out.extend_from_slice(b"\x1b_G");
        out.extend_from_slice(control.as_bytes());
        if !payload.is_empty() {
            out.push(b';');
            out.extend_from_slice(payload);
        }
        out.extend_from_slice(b"\x1b\\");
        return out;
    }
    let mut chunks = payload.chunks(CHUNK).peekable();
    let mut first = true;
    while let Some(chunk) = chunks.next() {
        let more = u8::from(chunks.peek().is_some());
        out.extend_from_slice(b"\x1b_G");
        if first {
            out.extend_from_slice(control.as_bytes());
            out.extend_from_slice(format!(",m={more}").as_bytes());
            first = false;
        } else {
            out.extend_from_slice(format!("m={more},q=2").as_bytes());
        }
        out.push(b';');
        out.extend_from_slice(chunk);
        out.extend_from_slice(b"\x1b\\");
    }
    out
}

/// The commands that put `image` on an outer kitty terminal as image `id`.
pub fn kitty_transmit(image: &ImageData, id: u32) -> Vec<u8> {
    let mut control = format!("a=t,q=2,i={id},t=d,f={}", image.format);
    if image.format != 100 {
        control.push_str(&format!(",s={},v={}", image.width, image.height));
    }
    let inflated;
    let bytes = if image.compressed && image.format == 100 {
        // A compressed PNG needs its inflated size (`S`) up front; inflating
        // it here is simpler than computing that.
        inflated = super::image_render::inflate(&image.bytes).unwrap_or_default();
        &inflated
    } else {
        if image.compressed {
            control.push_str(",o=z");
        }
        &image.bytes
    };
    let payload = base64::engine::general_purpose::STANDARD.encode(bytes);
    kitty_command(&control, payload.as_bytes())
}

// ---------------------------------------------------------------------------
// Scanner: pull graphics commands and pixel-size queries out of PTY output
// ---------------------------------------------------------------------------

/// A step of PTY output, in order, as [`InterceptScanner::feed`] splits it.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Piece {
    /// Bytes of the input chunk to hand to the emulator.
    Pass(std::ops::Range<usize>),
    /// Bytes held back from an earlier chunk (a possible sequence start that
    /// turned out not to be one), to hand to the emulator.
    Held(Vec<u8>),
    /// A complete kitty graphics command: what follows `ESC _ G`.
    Graphics(Vec<u8>),
    /// `CSI 14 t` (text area size in pixels) or `CSI 16 t` (cell size).
    WindowOp(u8),
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
enum ScanState {
    #[default]
    Ground,
    /// After `ESC`.
    Esc,
    /// After `ESC _`.
    ApcStart,
    /// Inside `ESC _ G …`.
    Apc,
    /// After an `ESC` inside the APC: `\` ends it.
    ApcEsc,
    /// After `ESC [` and digits.
    Csi,
}

/// Resumable splitter of the PTY byte stream. Graphics commands and the
/// pixel-size queries are taken out (the emulator would drop them) and
/// everything else passes through untouched and in order, so replies keep
/// their order too — a client detects support by whether the graphics reply
/// arrives before the reply to the `DA1` it sends right after.
///
/// Sequences may straddle reads, so a possible start at the end of a chunk is
/// held back until the next one decides it.
#[derive(Debug, Default)]
pub(crate) struct InterceptScanner {
    state: ScanState,
    held: Vec<u8>,
    payload: Vec<u8>,
    overflow: bool,
}

impl InterceptScanner {
    pub(crate) fn feed(&mut self, data: &[u8]) -> Vec<Piece> {
        let mut out = Vec::new();
        let mut start = 0;
        let mut i = 0;
        while i < data.len() {
            let b = data[i];
            match self.state {
                ScanState::Ground => match data[i..].iter().position(|&b| b == 0x1b) {
                    None => i = data.len(),
                    Some(k) => {
                        i += k;
                        if start < i {
                            out.push(Piece::Pass(start..i));
                        }
                        self.held.clear();
                        self.held.push(0x1b);
                        self.state = ScanState::Esc;
                        i += 1;
                        start = i;
                    }
                },
                ScanState::Esc => match b {
                    b'_' => {
                        self.held.push(b);
                        self.state = ScanState::ApcStart;
                        i += 1;
                        start = i;
                    }
                    b'[' => {
                        self.held.push(b);
                        self.state = ScanState::Csi;
                        i += 1;
                        start = i;
                    }
                    _ => {
                        // Not ours: release the ESC and look at `b` afresh.
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                },
                ScanState::ApcStart => {
                    if b == b'G' {
                        self.held.clear();
                        self.payload.clear();
                        self.overflow = false;
                        self.state = ScanState::Apc;
                        i += 1;
                        start = i;
                    } else {
                        // Some other APC: the emulator ignores it as before.
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                }
                ScanState::Apc => {
                    let rest = &data[i..];
                    let end = rest.iter().position(|&b| b == 0x1b);
                    let body = &rest[..end.unwrap_or(rest.len())];
                    if self.payload.len() + body.len() > MAX_APC_BYTES {
                        self.overflow = true;
                        self.payload.clear();
                    } else if !self.overflow {
                        self.payload.extend_from_slice(body);
                    }
                    match end {
                        Some(k) => {
                            i += k + 1;
                            self.state = ScanState::ApcEsc;
                        }
                        None => i = data.len(),
                    }
                    start = i;
                }
                ScanState::ApcEsc => {
                    if b == b'\\' {
                        let payload = std::mem::take(&mut self.payload);
                        if !std::mem::take(&mut self.overflow) {
                            out.push(Piece::Graphics(payload));
                        }
                        self.state = ScanState::Ground;
                        i += 1;
                        start = i;
                    } else {
                        // An ESC that doesn't terminate the string cancels it
                        // and starts a new sequence.
                        self.payload.clear();
                        self.overflow = false;
                        self.held.clear();
                        self.held.push(0x1b);
                        self.state = ScanState::Esc;
                        start = i;
                    }
                }
                ScanState::Csi => {
                    if b.is_ascii_digit() && self.held.len() < 6 {
                        self.held.push(b);
                        i += 1;
                        start = i;
                    } else if b == b't' && (self.held[2..] == *b"14" || self.held[2..] == *b"16") {
                        let op = if self.held[2..] == *b"14" { 14 } else { 16 };
                        self.held.clear();
                        out.push(Piece::WindowOp(op));
                        self.state = ScanState::Ground;
                        i += 1;
                        start = i;
                    } else {
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                }
            }
        }
        if self.state == ScanState::Ground && start < data.len() {
            out.push(Piece::Pass(start..data.len()));
        }
        out
    }
}

// ---------------------------------------------------------------------------
// Commands
// ---------------------------------------------------------------------------

/// A parsed graphics command's control data. Numbers default to 0 and
/// letters to their protocol defaults.
#[derive(Debug, Clone, Default)]
pub(crate) struct Command {
    /// `a`; `None` when absent (a continuation chunk).
    action: Option<u8>,
    medium: Option<u8>,
    format: Option<u32>,
    compression: Option<u8>,
    s: u32,
    v: u32,
    size: u32,
    offset: u32,
    i: u32,
    number: u32,
    p: u32,
    q: u32,
    more: bool,
    x: u32,
    y: u32,
    w: u32,
    h: u32,
    c: u32,
    r: u32,
    no_cursor_move: bool,
    unicode: bool,
    z: i32,
    x_offset: u32,
    y_offset: u32,
    parent_image: u32,
    parent_p: u32,
    h_offset: i32,
    v_offset: i32,
    delete: Option<u8>,
    feature: Option<u8>,
}

impl Command {
    /// Parse `<control>[;<payload>]`, returning the command and the payload.
    pub(crate) fn parse(raw: &[u8]) -> (Self, &[u8]) {
        let (control, payload) = match raw.iter().position(|&b| b == b';') {
            Some(k) => (&raw[..k], &raw[k + 1..]),
            None => (raw, &raw[raw.len()..]),
        };
        let mut cmd = Self::default();
        for pair in control.split(|&b| b == b',') {
            let Some(eq) = pair.iter().position(|&b| b == b'=') else {
                continue;
            };
            let (key, value) = (&pair[..eq], &pair[eq + 1..]);
            let [key] = key else { continue };
            let letter = value.first().copied().filter(|_| value.len() == 1);
            let num = std::str::from_utf8(value)
                .ok()
                .and_then(|s| s.parse::<i64>().ok());
            let unum = num.and_then(|n| u32::try_from(n).ok()).unwrap_or(0);
            let signed = num.and_then(|n| i32::try_from(n).ok()).unwrap_or(0);
            match key {
                b'a' => cmd.action = letter,
                b't' => cmd.medium = letter,
                b'f' => cmd.format = num.and_then(|n| u32::try_from(n).ok()),
                b'o' => cmd.compression = letter,
                b's' => cmd.s = unum,
                b'v' => cmd.v = unum,
                b'S' => cmd.size = unum,
                b'O' => cmd.offset = unum,
                b'i' => cmd.i = unum,
                b'I' => cmd.number = unum,
                b'p' => cmd.p = unum,
                b'q' => cmd.q = unum,
                b'm' => cmd.more = unum == 1,
                b'x' => cmd.x = unum,
                b'y' => cmd.y = unum,
                b'w' => cmd.w = unum,
                b'h' => cmd.h = unum,
                b'c' => cmd.c = unum,
                b'r' => cmd.r = unum,
                b'C' => cmd.no_cursor_move = unum == 1,
                b'U' => cmd.unicode = unum == 1,
                b'z' => cmd.z = signed,
                b'X' => cmd.x_offset = unum,
                b'Y' => cmd.y_offset = unum,
                b'P' => cmd.parent_image = unum,
                b'Q' => cmd.parent_p = unum,
                b'H' => cmd.h_offset = signed,
                b'V' => cmd.v_offset = signed,
                b'd' => cmd.delete = letter,
                b'e' => cmd.feature = letter,
                _ => {}
            }
        }
        (cmd, payload)
    }

    fn format(&self) -> u32 {
        self.format.unwrap_or(32)
    }
}

// ---------------------------------------------------------------------------
// Per-terminal state
// ---------------------------------------------------------------------------

/// What [`KittyGraphics::handle`] needs to know about the terminal's grid.
pub(crate) trait GridView {
    /// Cursor (column, row) on screen.
    fn cursor(&self) -> (u16, u16);
    /// Whether the alternate screen is showing.
    fn alt_screen(&self) -> bool;
    /// The placements marked on a screen cell for which `at(column, row)`
    /// holds.
    fn placements_where(&self, at: &dyn Fn(u16, u16) -> bool) -> HashSet<u32>;
}

/// A placement to anchor in the grid at the cursor: mark its cells and move
/// the cursor past it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Place {
    pub placement: u32,
    pub cols: u16,
    pub rows: u16,
    pub move_cursor: bool,
}

/// What a handled command asks of the terminal.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Outcome {
    /// Reply to write back to the program.
    pub reply: Option<String>,
    pub place: Option<Place>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// Drawn where its markers are in the grid; made on the alternate screen
    /// or not.
    Anchored { alt_screen: bool },
    /// `U=1`: drawn wherever the program writes its placeholder cells.
    Virtual,
    /// `P`/`Q`: drawn `h` columns and `v` rows from another placement.
    Relative {
        parent_image: u32,
        parent_p: u32,
        h: i32,
        v: i32,
    },
}

#[derive(Debug)]
struct Placement {
    image: Arc<ImageData>,
    /// The program's id for the image.
    image_id: u32,
    /// The program's id for the placement; 0 when it gave none.
    program_p: u32,
    cols: u16,
    rows: u16,
    src: [u32; 4],
    offset: (u32, u32),
    z: i32,
    kind: Kind,
}

#[derive(Debug)]
struct Stored {
    data: Arc<ImageData>,
    /// Transmission order, for evicting the oldest.
    seq: u64,
    /// Fresh assigned the id (the program gave none, or only a number).
    assigned: bool,
}

#[derive(Debug)]
struct Pending {
    cmd: Command,
    data: Vec<u8>,
    too_big: bool,
}

/// One terminal's kitty graphics: the program's images and placements.
#[derive(Debug, Default)]
pub(crate) struct KittyGraphics {
    host: GraphicsHost,
    /// The program's images, by the id it knows them by.
    images: HashMap<u32, Stored>,
    /// Image number (`I`) → the newest image id carrying it.
    numbers: HashMap<u32, u32>,
    /// Live placements, by the id their markers carry.
    placements: HashMap<u32, Placement>,
    /// A chunked transmission in progress.
    pending: Option<Pending>,
    next_assigned_id: u32,
    next_placement: u32,
    next_seq: u64,
    stored_bytes: usize,
}

/// Ids for images transmitted without one start here.
const ASSIGNED_ID_BASE: u32 = 0x7F00_0000;
/// How deep relative placements may nest.
const MAX_RELATIVE_DEPTH: usize = 8;

type Result<T> = std::result::Result<T, String>;

impl KittyGraphics {
    pub(crate) fn set_host(&mut self, host: GraphicsHost) {
        self.host = host;
    }

    pub(crate) fn host(&self) -> &GraphicsHost {
        &self.host
    }

    /// Whether anything could be on screen.
    pub(crate) fn has_placements(&self) -> bool {
        !self.placements.is_empty()
    }

    /// Handle one command (what followed `ESC _ G`).
    pub(crate) fn handle(&mut self, raw: &[u8], grid: &dyn GridView) -> Outcome {
        if !self.host.accepts_images() {
            // Stay silent, so a program's support query goes unanswered and
            // it falls back to text.
            return Outcome::default();
        }
        let (cmd, payload) = Command::parse(raw);

        // A continuation chunk carries no action.
        if let Some(pending) = self.pending.as_mut() {
            if cmd.action.is_none() {
                if pending.data.len() + payload.len() > MAX_TRANSMISSION_BYTES {
                    pending.too_big = true;
                    pending.data = Vec::new();
                } else if !pending.too_big {
                    pending.data.extend_from_slice(payload);
                }
                if cmd.more {
                    return Outcome::default();
                }
                let Some(Pending {
                    cmd: mut first,
                    data,
                    too_big,
                }) = self.pending.take()
                else {
                    return Outcome::default();
                };
                // The last chunk's `q` decides the reply's suppression.
                if cmd.q != 0 {
                    first.q = cmd.q;
                }
                if too_big {
                    return reply(&first, Err("EFBIG:image data too large".into()));
                }
                return self.complete(first, data, grid);
            }
            // Anything else aborts the upload.
            self.pending = None;
        }

        if cmd.i != 0 && cmd.number != 0 {
            return reply(&cmd, Err("EINVAL:both i and I specified".into()));
        }
        match cmd.action.unwrap_or(b't') {
            b't' | b'T' | b'q' => {
                if cmd.more {
                    if cmd.action == Some(b'q') {
                        return reply(&cmd, Err("EINVAL:chunked query".into()));
                    }
                    let too_big = payload.len() > MAX_TRANSMISSION_BYTES;
                    self.pending = Some(Pending {
                        cmd,
                        data: if too_big {
                            Vec::new()
                        } else {
                            payload.to_vec()
                        },
                        too_big,
                    });
                    return Outcome::default();
                }
                self.complete(cmd, payload.to_vec(), grid)
            }
            b'p' => {
                let result = self.put(&cmd, grid);
                reply_with(&cmd, result)
            }
            b'd' => {
                self.delete(&cmd, grid);
                Outcome::default()
            }
            // Animation (`f`, `a`, `c`) is not supported.
            _ => reply(&cmd, Err("EINVAL:unsupported action".into())),
        }
    }

    /// A transmission (or query) whose data has fully arrived.
    fn complete(&mut self, mut cmd: Command, data: Vec<u8>, grid: &dyn GridView) -> Outcome {
        if cmd.action == Some(b'q') {
            if let Some(feature) = cmd.feature {
                return feature_reply(&cmd, feature);
            }
            return reply(&cmd, load(&cmd, &data).map(|_| ()));
        }
        let image = match load(&cmd, &data) {
            Ok(image) => Arc::new(image),
            Err(e) => return reply(&cmd, Err(e)),
        };

        // The id the program will know this image by.
        let assigned = cmd.i == 0;
        let id = if assigned { self.assign_id() } else { cmd.i };
        if cmd.number != 0 {
            self.numbers.insert(cmd.number, id);
            cmd.i = id; // reported back with the number
        }
        // Same id again replaces the image, and its placements go with it.
        self.remove_image(id);
        self.make_room(image.bytes.len());
        self.stored_bytes += image.bytes.len();
        let seq = self.next_seq;
        self.next_seq += 1;
        self.images.insert(
            id,
            Stored {
                data: image,
                seq,
                assigned: assigned && cmd.number == 0,
            },
        );

        if cmd.action == Some(b'T') {
            let result = self.put_image(id, &cmd, grid);
            return reply_with(&cmd, result);
        }
        reply(&cmd, Ok(()))
    }

    fn assign_id(&mut self) -> u32 {
        loop {
            let id = ASSIGNED_ID_BASE.wrapping_add(self.next_assigned_id);
            self.next_assigned_id = self.next_assigned_id.wrapping_add(1);
            if id != 0 && !self.images.contains_key(&id) {
                return id;
            }
        }
    }

    /// Keep the stored data under [`MAX_STORED_BYTES`] with `incoming` more:
    /// drop images nothing shows, oldest first, then the oldest shown ones.
    fn make_room(&mut self, incoming: usize) {
        while self.stored_bytes + incoming > MAX_STORED_BYTES && !self.images.is_empty() {
            let placed: HashSet<u32> = self.placements.values().map(|p| p.image_id).collect();
            let victim = self
                .images
                .iter()
                .filter(|(id, _)| !placed.contains(id))
                .min_by_key(|(_, s)| s.seq)
                .or_else(|| self.images.iter().min_by_key(|(_, s)| s.seq))
                .map(|(id, _)| *id);
            match victim {
                Some(id) => self.remove_image(id),
                None => break,
            }
        }
    }

    /// Forget image `id` and every placement of it.
    fn remove_image(&mut self, id: u32) {
        if let Some(stored) = self.images.remove(&id) {
            self.stored_bytes -= stored.data.bytes.len();
            self.numbers.retain(|_, v| *v != id);
        }
        self.remove_placements(|p| p.image_id == id);
    }

    /// Remove the placements `which` selects, and the relative placements
    /// hanging off them.
    fn remove_placements(&mut self, which: impl Fn(&Placement) -> bool) -> HashSet<u32> {
        let mut gone_images = HashSet::new();
        self.placements.retain(|_, p| {
            let keep = !which(p);
            if !keep {
                gone_images.insert(p.image_id);
            }
            keep
        });
        // Orphaned relative placements go with their parents.
        loop {
            let parents: HashSet<(u32, u32)> = self
                .placements
                .values()
                .map(|p| (p.image_id, p.program_p))
                .collect();
            let before = self.placements.len();
            self.placements.retain(|_, p| match p.kind {
                Kind::Relative {
                    parent_image,
                    parent_p,
                    ..
                } => {
                    let found = if parent_p == 0 {
                        parents.iter().any(|(i, _)| *i == parent_image)
                    } else {
                        parents.contains(&(parent_image, parent_p))
                    };
                    if !found {
                        gone_images.insert(p.image_id);
                    }
                    found
                }
                _ => true,
            });
            if self.placements.len() == before {
                break;
            }
        }
        gone_images
    }

    /// Free images among `ids` that nothing shows any more; with `all`, every
    /// such image, else only those the program can't name (it gave no id).
    fn free_unplaced(&mut self, ids: &HashSet<u32>, all: bool) {
        let placed: HashSet<u32> = self.placements.values().map(|p| p.image_id).collect();
        let doomed: Vec<u32> = ids
            .iter()
            .copied()
            .filter(|id| !placed.contains(id))
            .filter(|id| all || self.images.get(id).is_some_and(|s| s.assigned))
            .collect();
        for id in doomed {
            self.remove_image(id);
        }
    }

    /// `a=p`: show an image transmitted earlier.
    fn put(&mut self, cmd: &Command, grid: &dyn GridView) -> Result<Option<Place>> {
        let id = if cmd.i != 0 {
            cmd.i
        } else if cmd.number != 0 {
            *self
                .numbers
                .get(&cmd.number)
                .ok_or_else(|| "ENOENT:no image with this number".to_string())?
        } else {
            return Err("EINVAL:no image id".into());
        };
        self.put_image(id, cmd, grid)
    }

    fn put_image(&mut self, id: u32, cmd: &Command, grid: &dyn GridView) -> Result<Option<Place>> {
        let image = self
            .images
            .get(&id)
            .map(|s| s.data.clone())
            .ok_or_else(|| "ENOENT:no such image".to_string())?;
        let src = source_rect(cmd, &image);
        let (cols, rows) = self.footprint(src, cmd);

        let kind = if cmd.parent_image != 0 {
            if cmd.unicode {
                return Err("EINVAL:a virtual placement cannot be relative".into());
            }
            let parent_exists = self.placements.values().any(|p| {
                p.image_id == cmd.parent_image && (cmd.parent_p == 0 || p.program_p == cmd.parent_p)
            });
            if !parent_exists {
                return Err("ENOPARENT:no such parent placement".into());
            }
            Kind::Relative {
                parent_image: cmd.parent_image,
                parent_p: cmd.parent_p,
                h: cmd.h_offset,
                v: cmd.v_offset,
            }
        } else if cmd.unicode {
            Kind::Virtual
        } else {
            Kind::Anchored {
                alt_screen: grid.alt_screen(),
            }
        };

        if cmd.p != 0 {
            // A program's placement id names one placement: placing it again
            // moves it.
            self.remove_placements(|p| p.image_id == id && p.program_p == cmd.p);
        }
        let pid = self.alloc_placement();
        self.placements.insert(
            pid,
            Placement {
                image,
                image_id: id,
                program_p: cmd.p,
                cols,
                rows,
                src,
                offset: (cmd.x_offset, cmd.y_offset),
                z: cmd.z,
                kind,
            },
        );
        Ok(match kind {
            Kind::Anchored { .. } => Some(Place {
                placement: pid,
                cols,
                rows,
                move_cursor: !cmd.no_cursor_move,
            }),
            _ => None,
        })
    }

    /// The cells a placement covers: as given, or from the source size and
    /// the cell size, one side following the other's aspect ratio.
    fn footprint(&self, src: [u32; 4], cmd: &Command) -> (u16, u16) {
        let (cw, ch) = self.host.layout_cell_size();
        let (cw, ch) = (f64::from(cw), f64::from(ch));
        let (w, h) = (f64::from(src[2].max(1)), f64::from(src[3].max(1)));
        let (cols, rows) = match (cmd.c, cmd.r) {
            (0, 0) => (
                ((w + f64::from(cmd.x_offset)) / cw).ceil(),
                ((h + f64::from(cmd.y_offset)) / ch).ceil(),
            ),
            (c, 0) => {
                let c = f64::from(c);
                (c, (c * cw * h / w / ch).ceil())
            }
            (0, r) => {
                let r = f64::from(r);
                ((r * ch * w / h / cw).ceil(), r)
            }
            (c, r) => (f64::from(c), f64::from(r)),
        };
        let clamp = |v: f64| (v as u32).clamp(1, MAX_PLACEMENT_CELLS) as u16;
        (clamp(cols), clamp(rows))
    }

    fn alloc_placement(&mut self) -> u32 {
        loop {
            self.next_placement = self.next_placement.wrapping_add(1);
            let p = self.next_placement;
            if p != 0 && !self.placements.contains_key(&p) {
                return p;
            }
        }
    }

    /// `a=d`: lower case removes placements, upper case also frees the
    /// images left unshown. Positional deletions go by the markers on screen
    /// and, as the protocol says, never touch virtual placements.
    fn delete(&mut self, cmd: &Command, grid: &dyn GridView) {
        let which = cmd.delete.unwrap_or(b'a');
        let free = which.is_ascii_uppercase();
        let (x, y) = (
            cmd.x.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
            cmd.y.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
        );
        let by_ids = |this: &mut Self, ids: Vec<u32>, p: u32| {
            let ids: HashSet<u32> = ids.into_iter().collect();
            let gone = this.remove_placements(|pl| {
                ids.contains(&pl.image_id) && (p == 0 || pl.program_p == p)
            });
            if free {
                // Upper case frees the data even of an image the program
                // named: it asked for the image to go.
                this.free_unplaced(&gone.union(&ids).copied().collect(), true);
            } else {
                this.free_unplaced(&gone, false);
            }
        };
        let marked = match which.to_ascii_lowercase() {
            b'i' => return by_ids(self, vec![cmd.i], cmd.p),
            b'n' => {
                if let Some(&id) = self.numbers.get(&cmd.number) {
                    by_ids(self, vec![id], cmd.p);
                }
                return;
            }
            b'r' => {
                let (lo, hi) = (cmd.x, cmd.y);
                let ids = self
                    .images
                    .keys()
                    .copied()
                    .filter(|id| (lo..=hi).contains(id))
                    .collect();
                return by_ids(self, ids, 0);
            }
            b'z' => {
                let z = cmd.z;
                let gone = self.remove_placements(|p| p.kind != Kind::Virtual && p.z == z);
                self.free_unplaced(&gone, free);
                return;
            }
            b'a' => grid.placements_where(&|_, _| true),
            b'c' => {
                let (cx, cy) = grid.cursor();
                grid.placements_where(&move |c, r| c == cx && r == cy)
            }
            b'p' => grid.placements_where(&move |c, r| c == x && r == y),
            b'q' => {
                let z = cmd.z;
                grid.placements_where(&move |c, r| c == x && r == y)
                    .into_iter()
                    .filter(|pid| self.placements.get(pid).is_some_and(|p| p.z == z))
                    .collect()
            }
            b'x' => grid.placements_where(&move |c, _| c == x),
            b'y' => grid.placements_where(&move |_, r| r == y),
            // Animation frames (`f`) and anything unknown.
            _ => return,
        };
        let all_visible = which.eq_ignore_ascii_case(&b'a');
        let mut gone = HashSet::new();
        let pids: Vec<u32> = self.placements.keys().copied().collect();
        for pid in pids {
            let Some(p) = self.placements.get(&pid) else {
                continue;
            };
            let hit = match p.kind {
                Kind::Anchored { .. } => marked.contains(&pid),
                // Shown wherever their parent is; "everything visible" means
                // them too, a cell position doesn't.
                Kind::Relative { .. } => all_visible,
                Kind::Virtual => false,
            };
            if hit {
                if let Some(p) = self.placements.remove(&pid) {
                    gone.insert(p.image_id);
                }
            }
        }
        // Relative placements whose parent just went go too.
        gone.extend(self.remove_placements(|_| false));
        self.free_unplaced(&gone, free);
    }

    /// The program left the alternate screen: what it placed there is gone,
    /// as in kitty, which keeps each screen's images apart.
    pub(crate) fn forget_alt_screen(&mut self) {
        let gone = self.remove_placements(|p| p.kind == Kind::Anchored { alt_screen: true });
        self.free_unplaced(&gone, false);
    }

    /// Keep only the anchored placements whose markers are among `alive` (a
    /// scan of the whole grid found them); the rest scrolled out of the
    /// scrollback or were cleared.
    pub(crate) fn retain_anchored(&mut self, alive: &HashSet<u32>, alt_screen: bool) {
        let dead: Vec<u32> = self
            .placements
            .iter()
            .filter(|(pid, p)| {
                matches!(p.kind, Kind::Anchored { alt_screen: a } if a == alt_screen)
                    && !alive.contains(pid)
            })
            .map(|(pid, _)| *pid)
            .collect();
        if dead.is_empty() {
            return;
        }
        let mut gone = HashSet::new();
        for pid in dead {
            if let Some(p) = self.placements.remove(&pid) {
                gone.insert(p.image_id);
            }
        }
        gone.extend(self.remove_placements(|_| false));
        self.free_unplaced(&gone, false);
    }

    /// What to draw this frame: each anchored placement at the screen
    /// position its markers put it (`origins`: placement → top-left cell),
    /// the relative ones next to their parents, and the program's own
    /// placeholder cells (`placeholders`, in reading order) as pieces of
    /// their virtual placements. Sorted by z, bottom first.
    pub(crate) fn draws(
        &self,
        origins: &HashMap<u32, (i32, i32)>,
        placeholders: &[PlaceholderCell],
    ) -> Vec<ImageDraw> {
        let mut draws = Vec::new();
        // Where each placement's top-left is, for relative placements.
        let mut at: HashMap<u32, (i32, i32)> = HashMap::new();
        for (&pid, &origin) in origins {
            let Some(p) = self.placements.get(&pid) else {
                continue;
            };
            if !matches!(p.kind, Kind::Anchored { .. }) {
                continue;
            }
            at.insert(pid, origin);
            draws.push(self.draw_of(pid, p, origin));
        }

        for piece in self.placeholder_pieces(placeholders) {
            at.entry(piece.placement)
                .and_modify(|o| *o = (o.0.min(piece.origin.0), o.1.min(piece.origin.1)))
                .or_insert(piece.origin);
            draws.push(piece.draw);
        }

        // Relative placements, a generation at a time.
        for _ in 0..MAX_RELATIVE_DEPTH {
            let mut added = false;
            for (&pid, p) in &self.placements {
                let Kind::Relative {
                    parent_image,
                    parent_p,
                    h,
                    v,
                } = p.kind
                else {
                    continue;
                };
                if at.contains_key(&pid) {
                    continue;
                }
                let parent = self.placements.iter().find(|(id, q)| {
                    **id != pid
                        && q.image_id == parent_image
                        && (parent_p == 0 || q.program_p == parent_p)
                        && at.contains_key(id)
                });
                if let Some((parent_pid, _)) = parent {
                    let (px, py) = at[parent_pid];
                    let origin = (px + h, py + v);
                    at.insert(pid, origin);
                    draws.push(self.draw_of(pid, p, origin));
                    added = true;
                }
            }
            if !added {
                break;
            }
        }
        draws.sort_by_key(|d| d.z);
        draws
    }

    fn draw_of(&self, pid: u32, p: &Placement, origin: (i32, i32)) -> ImageDraw {
        ImageDraw {
            image: p.image.clone(),
            placement: pid,
            grid: (p.cols, p.rows),
            src: p.src,
            part: [0, 0, p.cols, p.rows],
            at: origin,
            z: p.z,
            offset: p.offset,
        }
    }

    /// The program's placeholder cells as rectangles of their virtual
    /// placements, with the diacritics it left out inferred from the cell to
    /// the left as the protocol says.
    fn placeholder_pieces(&self, cells: &[PlaceholderCell]) -> Vec<PlaceholderPiece> {
        // (screen row, screen col, placement id, grid row, grid col)
        let mut resolved: Vec<(u16, u16, u32, u16, u16)> = Vec::new();
        let mut prev: Option<(PlaceholderCell, u16, u16, u16)> = None; // cell, row, col, msb
        for cell in cells {
            let left = prev.filter(|(l, ..)| {
                l.row == cell.row
                    && l.col + 1 == cell.col
                    && l.image == cell.image
                    && l.placement == cell.placement
            });
            let (row, col, msb) = match (cell.marks, left) {
                ([None, None, None], Some((_, lr, lc, lm))) => (lr, lc + 1, lm),
                ([Some(r), None, None], Some((_, lr, lc, lm))) if lr == r => (r, lc + 1, lm),
                ([Some(r), Some(c), None], Some((_, lr, lc, lm))) if lr == r && lc + 1 == c => {
                    (r, c, lm)
                }
                ([r, c, m], _) => (r.unwrap_or(0), c.unwrap_or(0), m.unwrap_or(0)),
            };
            prev = Some((*cell, row, col, msb));
            let image_id = cell.image | (u32::from(msb) << 24);
            let found = self.placements.iter().find(|(_, p)| {
                p.kind == Kind::Virtual
                    && p.image_id == image_id
                    && (cell.placement == 0 || p.program_p == cell.placement)
            });
            if let Some((&pid, p)) = found {
                if row < p.rows && col < p.cols {
                    resolved.push((cell.row, cell.col, pid, row, col));
                }
            }
        }

        // Horizontal runs: consecutive screen columns showing consecutive
        // grid columns of one placement's row.
        let mut runs: Vec<(u16, u16, u32, u16, u16, u16)> = Vec::new(); // srow, scol, pid, grow, gcol, len
        for (srow, scol, pid, grow, gcol) in resolved {
            if let Some(last) = runs.last_mut() {
                if last.0 == srow
                    && last.1 + last.5 == scol
                    && last.2 == pid
                    && last.3 == grow
                    && last.4 + last.5 == gcol
                {
                    last.5 += 1;
                    continue;
                }
            }
            runs.push((srow, scol, pid, grow, gcol, 1));
        }
        // Stack runs that continue each other downwards into rectangles.
        let mut rects: Vec<(u16, u16, u32, u16, u16, u16, u16)> = Vec::new(); // + height
        for run in runs {
            let (srow, scol, pid, grow, gcol, len) = run;
            if let Some(rect) = rects.iter_mut().find(|r| {
                r.0 + r.6 == srow
                    && r.1 == scol
                    && r.2 == pid
                    && r.3 + r.6 == grow
                    && r.4 == gcol
                    && r.5 == len
            }) {
                rect.6 += 1;
            } else {
                rects.push((srow, scol, pid, grow, gcol, len, 1));
            }
        }
        rects
            .into_iter()
            .filter_map(|(srow, scol, pid, grow, gcol, len, height)| {
                let p = self.placements.get(&pid)?;
                let mut draw = self.draw_of(pid, p, (i32::from(scol), i32::from(srow)));
                draw.part = [gcol, grow, len, height];
                Some(PlaceholderPiece {
                    placement: pid,
                    origin: (
                        i32::from(scol) - i32::from(gcol),
                        i32::from(srow) - i32::from(grow),
                    ),
                    draw,
                })
            })
            .collect()
    }
}

/// A rectangle of placeholder cells and where its placement's top-left is.
struct PlaceholderPiece {
    placement: u32,
    origin: (i32, i32),
    draw: ImageDraw,
}

fn reply(cmd: &Command, result: Result<()>) -> Outcome {
    Outcome {
        reply: reply_text(cmd, &result),
        place: None,
    }
}

fn reply_with(cmd: &Command, result: Result<Option<Place>>) -> Outcome {
    match result {
        Ok(place) => Outcome {
            reply: reply_text(cmd, &Ok(())),
            place,
        },
        Err(e) => reply(cmd, Err(e)),
    }
}

fn reply_text(cmd: &Command, result: &Result<()>) -> Option<String> {
    if cmd.i == 0 && cmd.number == 0 {
        return None;
    }
    let message = match result {
        Ok(()) if cmd.q >= 1 => return None,
        Ok(()) => "OK",
        Err(_) if cmd.q >= 2 => return None,
        Err(e) => e.as_str(),
    };
    let mut keys = format!("i={}", cmd.i);
    if cmd.number != 0 {
        keys.push_str(&format!(",I={}", cmd.number));
    }
    if cmd.p != 0 {
        keys.push_str(&format!(",p={}", cmd.p));
    }
    Some(format!("\x1b_G{keys};{message}\x1b\\"))
}

/// The answer to a feature query (`a=q,e=<action>`): the keys asked about
/// that are supported, with their values.
fn feature_reply(cmd: &Command, feature: u8) -> Outcome {
    if !matches!(feature, b't' | b'T' | b'p' | b'q' | b'd') {
        return reply(cmd, Err("EINVAL:unsupported action".into()));
    }
    if cmd.i == 0 || cmd.q >= 1 {
        return Outcome::default();
    }
    let mut keys = format!("i={},e={}", cmd.i, feature as char);
    if cmd.unicode {
        keys.push_str(",U=1");
    }
    if cmd.no_cursor_move {
        keys.push_str(",C=1");
    }
    if let Some(t) = cmd.medium.filter(|t| matches!(t, b'd' | b'f' | b't')) {
        keys.push_str(&format!(",t={}", t as char));
    }
    if cmd.compression == Some(b'z') {
        keys.push_str(",o=z");
    }
    if let Some(f) = cmd.format.filter(|f| matches!(f, 24 | 32 | 100)) {
        keys.push_str(&format!(",f={f}"));
    }
    Outcome {
        reply: Some(format!("\x1b_G{keys};OK\x1b\\")),
        place: None,
    }
}

/// An image's data, ready to send on: base64, plus its size in pixels when
/// known.

/// The pixel size in a PNG's header.
fn png_size(bytes: &[u8]) -> Option<(u32, u32)> {
    if bytes.get(..8)? != b"\x89PNG\r\n\x1a\n" || bytes.get(12..16)? != b"IHDR" {
        return None;
    }
    let width = u32::from_be_bytes(bytes.get(16..20)?.try_into().ok()?);
    let height = u32::from_be_bytes(bytes.get(20..24)?.try_into().ok()?);
    Some((width, height))
}

/// Turn a transmission's payload into an image. Files are read here: the
/// outer terminal may be on another machine, and the data is needed anyway
/// to draw it any other way.
fn load(cmd: &Command, payload: &[u8]) -> Result<ImageData> {
    let format = cmd.format();
    if !matches!(format, 24 | 32 | 100) {
        return Err("EINVAL:unsupported format".into());
    }
    if cmd.compression.is_some_and(|o| o != b'z') {
        return Err("EINVAL:unsupported compression".into());
    }
    let bytes = match cmd.medium.unwrap_or(b'd') {
        b'd' => {
            let clean: Vec<u8> = payload
                .iter()
                .copied()
                .filter(|b| !b.is_ascii_whitespace())
                .collect();
            base64::engine::general_purpose::STANDARD
                .decode(&clean)
                .or_else(|_| base64::engine::general_purpose::STANDARD_NO_PAD.decode(&clean))
                .map_err(|_| "EINVAL:bad base64 data".to_string())?
        }
        b'f' | b't' => read_image_file(cmd, payload).ok_or("EBADF:Failed to read image file")?,
        _ => return Err("EBADF:Failed to read image file".into()),
    };
    if bytes.is_empty() {
        return Err("ENODATA:no image data".into());
    }
    let compressed = cmd.compression == Some(b'z');
    let (width, height) = if format == 100 {
        let size = if compressed {
            super::image_render::inflate(&bytes).and_then(|png| png_size(&png))
        } else {
            png_size(&bytes)
        };
        size.ok_or("EINVAL:not a PNG image")?
    } else {
        if cmd.s == 0 || cmd.v == 0 {
            return Err("EINVAL:missing image size".into());
        }
        let need = cmd.s as usize * cmd.v as usize * if format == 24 { 3 } else { 4 };
        if !compressed && bytes.len() < need {
            return Err("ENODATA:insufficient image data".into());
        }
        (cmd.s, cmd.v)
    };
    if width == 0 || height == 0 {
        return Err("EINVAL:empty image".into());
    }
    Ok(ImageData::new(format, compressed, width, height, bytes))
}

/// Read the file a `t=f` / `t=t` transmission names, with the protocol's
/// safety rules: a regular file, not under `/proc`, `/sys` or `/dev`; a
/// temporary file is deleted afterwards only from a temp directory and when
/// its path contains `tty-graphics-protocol`.
fn read_image_file(cmd: &Command, payload: &[u8]) -> Option<Vec<u8>> {
    use std::io::{Read, Seek, SeekFrom};
    let decoded = base64::engine::general_purpose::STANDARD
        .decode(payload)
        .ok()?;
    let path = std::path::PathBuf::from(String::from_utf8(decoded).ok()?);
    let real = std::fs::canonicalize(&path).ok()?;
    if ["/proc", "/sys", "/dev"]
        .iter()
        .any(|p| real.starts_with(p))
    {
        return None;
    }
    let meta = std::fs::metadata(&real).ok()?;
    if !meta.is_file() || meta.len() > MAX_FILE_BYTES {
        return None;
    }
    let mut file = std::fs::File::open(&real).ok()?;
    if cmd.offset != 0 {
        file.seek(SeekFrom::Start(u64::from(cmd.offset))).ok()?;
    }
    let mut bytes = Vec::new();
    if cmd.size != 0 {
        file.take(u64::from(cmd.size))
            .read_to_end(&mut bytes)
            .ok()?;
    } else {
        file.read_to_end(&mut bytes).ok()?;
    }
    if cmd.medium == Some(b't') && is_deletable_temp_file(&real) {
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&real);
    }
    Some(bytes)
}

fn is_deletable_temp_file(path: &std::path::Path) -> bool {
    if !path.to_string_lossy().contains("tty-graphics-protocol") {
        return false;
    }
    let mut dirs = vec![
        std::path::PathBuf::from("/tmp"),
        std::path::PathBuf::from("/dev/shm"),
        std::env::temp_dir(),
    ];
    if let Some(t) = std::env::var_os("TMPDIR") {
        dirs.push(t.into());
    }
    dirs.iter().any(|d| {
        std::fs::canonicalize(d)
            .map(|d| path.starts_with(d))
            .unwrap_or(false)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Default)]
    struct Screen {
        cursor: (u16, u16),
        alt: bool,
        /// (column, row, placement)
        marks: Vec<(u16, u16, u32)>,
    }

    impl GridView for Screen {
        fn cursor(&self) -> (u16, u16) {
            self.cursor
        }
        fn alt_screen(&self) -> bool {
            self.alt
        }
        fn placements_where(&self, at: &dyn Fn(u16, u16) -> bool) -> HashSet<u32> {
            self.marks
                .iter()
                .filter(|(c, r, _)| at(*c, *r))
                .map(|(_, _, p)| *p)
                .collect()
        }
    }

    fn screen() -> Screen {
        Screen::default()
    }

    fn graphics() -> KittyGraphics {
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Kitty);
        host.set_cell_size(10, 20);
        let mut k = KittyGraphics::default();
        k.set_host(host);
        k
    }

    fn b64(bytes: &[u8]) -> String {
        base64::engine::general_purpose::STANDARD.encode(bytes)
    }

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut v = b"\x89PNG\r\n\x1a\n\0\0\0\x0dIHDR".to_vec();
        v.extend_from_slice(&width.to_be_bytes());
        v.extend_from_slice(&height.to_be_bytes());
        v.extend_from_slice(b"\x08\x06\0\0\0rest-of-png");
        v
    }

    fn show(k: &mut KittyGraphics, id: u32, w: u32, h: u32, extra: &str) -> Place {
        let cmd = format!("a=T,f=100,i={id}{extra};{}", b64(&png(w, h)));
        k.handle(cmd.as_bytes(), &screen())
            .place
            .expect("a placement to anchor")
    }

    #[test]
    fn diacritics_are_sorted_combining_marks() {
        assert!(DIACRITICS.windows(2).all(|w| w[0] < w[1]));
        assert_eq!(diacritic(0), Some('\u{0305}'));
        assert_eq!(diacritic_index('\u{030D}'), Some(1));
        use unicode_segmentation::UnicodeSegmentation;
        use unicode_width::UnicodeWidthStr;
        for &cp in &DIACRITICS {
            let s: String = [PLACEHOLDER, char::from_u32(cp).unwrap()].iter().collect();
            assert_eq!(s.graphemes(true).count(), 1, "U+{cp:04X}");
            assert_eq!(s.width(), 1, "U+{cp:04X}");
        }
    }

    #[test]
    fn scanner_extracts_graphics_and_passes_the_rest_in_order() {
        let mut s = InterceptScanner::default();
        let data = b"ab\x1b_Ga=q,i=1;AAAA\x1b\\\x1b[c\x1b[16tz";
        assert_eq!(
            s.feed(data),
            vec![
                Piece::Pass(0..2),
                Piece::Graphics(b"a=q,i=1;AAAA".to_vec()),
                Piece::Held(b"\x1b[".to_vec()),
                Piece::Pass(21..22),
                Piece::WindowOp(16),
                Piece::Pass(27..28),
            ]
        );
    }

    #[test]
    fn scanner_resumes_across_chunk_boundaries() {
        let data = b"x\x1b_Gi=7;QUJD\x1b\\y\x1b[14t";
        for split in 0..data.len() {
            let mut s = InterceptScanner::default();
            let mut passed = Vec::new();
            let mut events = Vec::new();
            for chunk in [&data[..split], &data[split..]] {
                for piece in s.feed(chunk) {
                    match piece {
                        Piece::Pass(r) => passed.extend_from_slice(&chunk[r]),
                        Piece::Held(b) => passed.extend_from_slice(&b),
                        other => events.push(other),
                    }
                }
            }
            assert_eq!(passed, b"xy", "split at {split}");
            assert_eq!(
                events,
                vec![Piece::Graphics(b"i=7;QUJD".to_vec()), Piece::WindowOp(14)],
                "split at {split}"
            );
        }
    }

    #[test]
    fn scanner_leaves_other_sequences_alone() {
        let data = b"\x1b]0;title\x07\x1b_Xother\x1b\\\x1b[1;31m\x1b[18t\x1bM";
        let mut s = InterceptScanner::default();
        let mut passed = Vec::new();
        for piece in s.feed(data) {
            match piece {
                Piece::Pass(r) => passed.extend_from_slice(&data[r]),
                Piece::Held(b) => passed.extend_from_slice(&b),
                other => panic!("unexpected {other:?}"),
            }
        }
        assert_eq!(passed, data);
    }

    #[test]
    fn query_is_answered_unless_graphics_are_off() {
        let q = b"i=31,s=1,v=1,a=q,t=d,f=24;AAAA";
        let mut k = graphics();
        assert_eq!(
            k.handle(q, &screen()).reply.as_deref(),
            Some("\x1b_Gi=31;OK\x1b\\")
        );
        assert!(k.images.is_empty(), "a query stores nothing");
        k.host().set_backend(GraphicsBackend::Off);
        assert_eq!(k.handle(q, &screen()), Outcome::default());
    }

    #[test]
    fn transmit_and_display_anchors_a_placement_of_the_right_size() {
        let mut k = graphics();
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(25, 50)));
        let out = k.handle(cmd.as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=5;OK\x1b\\"));
        let place = out.place.unwrap();
        // 25x50 px over 10x20 px cells → 3 columns, 3 rows.
        assert_eq!((place.cols, place.rows, place.move_cursor), (3, 3, true));
        let draws = k.draws(&HashMap::from([(place.placement, (4, 2))]), &[]);
        assert_eq!(draws.len(), 1);
        assert_eq!(draws[0].at, (4, 2));
        assert_eq!(draws[0].src, [0, 0, 25, 50]);
        assert_eq!(draws[0].image.width, 25);
    }

    #[test]
    fn chunked_transmission_completes_on_the_last_chunk() {
        let mut k = graphics();
        let data = b64(&png(10, 20));
        let (a, b) = data.split_at(8);
        assert_eq!(
            k.handle(format!("a=t,f=100,i=9,m=1;{a}").as_bytes(), &screen()),
            Outcome::default()
        );
        let out = k.handle(format!("m=0;{b}").as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        let place = k.handle(b"a=p,i=9,c=4,r=2,C=1", &screen()).place.unwrap();
        assert_eq!((place.cols, place.rows, place.move_cursor), (4, 2, false));
    }

    #[test]
    fn one_given_dimension_keeps_the_aspect_ratio() {
        let mut k = graphics();
        // 100x100 px, 10x20 px cells: 10 columns wide is 5 rows tall.
        let place = show(&mut k, 1, 100, 100, ",c=10");
        assert_eq!((place.cols, place.rows), (10, 5));
    }

    #[test]
    fn raw_pixels_need_their_size_and_enough_data() {
        let mut k = graphics();
        let ok = format!("a=t,f=24,s=2,v=1,i=1;{}", b64(&[0; 6]));
        assert_eq!(
            k.handle(ok.as_bytes(), &screen()).reply.as_deref(),
            Some("\x1b_Gi=1;OK\x1b\\")
        );
        let short = format!("a=t,f=32,s=2,v=2,i=2;{}", b64(&[0; 6]));
        assert!(k
            .handle(short.as_bytes(), &screen())
            .reply
            .unwrap()
            .contains("ENODATA"));
    }

    #[test]
    fn replies_follow_q_and_need_an_id() {
        let mut k = graphics();
        let img = b64(&png(1, 1));
        assert_eq!(
            k.handle(format!("a=t,f=100,q=1,i=3;{img}").as_bytes(), &screen())
                .reply,
            None
        );
        assert_eq!(
            k.handle(format!("a=t,f=100;{img}").as_bytes(), &screen())
                .reply,
            None
        );
        assert_eq!(
            k.handle(b"a=p,i=404", &screen()).reply.as_deref(),
            Some("\x1b_Gi=404;ENOENT:no such image\x1b\\")
        );
        assert_eq!(k.handle(b"a=p,i=404,q=2", &screen()).reply, None);
        let reply = k
            .handle(format!("a=t,f=100,I=13;{img}").as_bytes(), &screen())
            .reply
            .unwrap();
        assert!(
            reply.starts_with("\x1b_Gi=") && reply.ends_with(",I=13;OK\x1b\\"),
            "{reply}"
        );
        assert!(k.handle(b"a=p,I=13", &screen()).place.is_some());
    }

    #[test]
    fn delete_by_id_lower_case_keeps_the_data() {
        let mut k = graphics();
        let place = show(&mut k, 5, 10, 20, "");
        k.handle(b"a=d,d=i,i=5", &screen());
        assert!(!k.placements.contains_key(&place.placement));
        assert!(k.images.contains_key(&5));
        k.handle(b"a=d,d=I,i=5", &screen());
        assert!(k.images.is_empty());
    }

    #[test]
    fn positional_delete_goes_by_the_markers_on_screen() {
        let mut k = graphics();
        let a = show(&mut k, 1, 10, 20, "");
        let b = show(&mut k, 2, 10, 20, "");
        let mut grid = screen();
        grid.marks = vec![(0, 0, a.placement), (5, 3, b.placement)];
        k.handle(b"a=d,d=p,x=6,y=4", &grid);
        assert!(k.placements.contains_key(&a.placement));
        assert!(!k.placements.contains_key(&b.placement));
        k.handle(b"a=d", &grid);
        assert!(k.placements.is_empty());
        // Lower case: the data stays for another put.
        assert_eq!(k.images.len(), 2);
    }

    #[test]
    fn anonymous_images_go_with_their_last_placement() {
        let mut k = graphics();
        let cmd = format!("a=T,f=100;{}", b64(&png(10, 20)));
        let place = k.handle(cmd.as_bytes(), &screen()).place.unwrap();
        assert_eq!(k.images.len(), 1);
        k.retain_anchored(&HashSet::new(), false);
        assert!(!k.placements.contains_key(&place.placement));
        assert!(k.images.is_empty());
    }

    #[test]
    fn leaving_the_alternate_screen_drops_its_placements() {
        let mut k = graphics();
        let main = show(&mut k, 1, 10, 20, "");
        let mut alt = screen();
        alt.alt = true;
        let cmd = format!("a=T,f=100,i=2;{}", b64(&png(10, 20)));
        let on_alt = k.handle(cmd.as_bytes(), &alt).place.unwrap();
        k.forget_alt_screen();
        assert!(k.placements.contains_key(&main.placement));
        assert!(!k.placements.contains_key(&on_alt.placement));
    }

    #[test]
    fn a_program_placement_id_moves_rather_than_duplicates() {
        let mut k = graphics();
        let first = show(&mut k, 1, 10, 20, ",p=7");
        let second = k.handle(b"a=p,i=1,p=7", &screen()).place.unwrap();
        assert!(!k.placements.contains_key(&first.placement));
        assert!(k.placements.contains_key(&second.placement));
    }

    #[test]
    fn retransmitting_an_id_replaces_the_image() {
        let mut k = graphics();
        let first = show(&mut k, 1, 10, 20, "");
        k.handle(
            format!("a=t,f=100,i=1;{}", b64(&png(30, 20))).as_bytes(),
            &screen(),
        );
        assert!(!k.placements.contains_key(&first.placement));
        assert_eq!(k.images[&1].data.width, 30);
    }

    #[test]
    fn relative_placements_follow_their_parent() {
        let mut k = graphics();
        let parent = show(&mut k, 1, 10, 20, ",p=1");
        k.handle(
            format!("a=t,f=100,i=2;{}", b64(&png(10, 20))).as_bytes(),
            &screen(),
        );
        let out = k.handle(b"a=p,i=2,P=1,Q=1,H=3,V=-1", &screen());
        assert_eq!(out.place, None, "a relative placement is not anchored");
        let draws = k.draws(&HashMap::from([(parent.placement, (10, 5))]), &[]);
        let child = draws
            .iter()
            .find(|d| d.image.width == 10 && d.at != (10, 5))
            .unwrap();
        assert_eq!(child.at, (13, 4));
        assert!(k
            .handle(b"a=p,i=2,P=9,Q=9", &screen())
            .reply
            .unwrap()
            .contains("ENOPARENT"));
        // Deleting the parent takes the child along.
        k.handle(b"a=d,d=i,i=1", &screen());
        assert!(k.placements.is_empty());
    }

    #[test]
    fn program_placeholders_become_pieces_of_their_virtual_placement() {
        let mut k = graphics();
        k.handle(
            format!("a=t,f=100,i=42;{}", b64(&png(30, 40))).as_bytes(),
            &screen(),
        );
        assert_eq!(k.handle(b"a=p,U=1,i=42,c=3,r=2", &screen()).place, None);
        let cell = |col, row, marks: [Option<u16>; 3]| PlaceholderCell {
            col,
            row,
            image: 42,
            placement: 0,
            marks,
        };
        // Row 0 written in full; row 1 with only its row diacritic on the
        // first cell and nothing after (inferred from the left).
        let cells = [
            cell(5, 1, [Some(0), Some(0), None]),
            cell(6, 1, [Some(0), Some(1), None]),
            cell(7, 1, [Some(0), Some(2), None]),
            cell(5, 2, [Some(1), None, None]),
            cell(6, 2, [None, None, None]),
            cell(7, 2, [None, None, None]),
        ];
        let draws = k.draws(&HashMap::new(), &cells);
        assert_eq!(draws.len(), 1, "{draws:?}");
        assert_eq!(draws[0].part, [0, 0, 3, 2]);
        assert_eq!(draws[0].at, (5, 1));
        // `a=d` leaves virtual placements alone.
        k.handle(b"a=d", &screen());
        assert_eq!(k.draws(&HashMap::new(), &cells).len(), 1);
    }

    #[test]
    fn markers_round_trip_after_text_marks() {
        let mut zw = vec!['\u{0301}'];
        zw.extend(marker_chars(0x0012_3456, 7, 300));
        assert_eq!(parse_marker(&zw), Some((0x0012_3456, 7, 300)));
        assert_eq!(without_marker(&zw), ['\u{0301}']);
        assert_eq!(parse_marker(&['\u{0301}']), None);
    }

    #[test]
    fn clipping_and_source_of_a_part() {
        let image = Arc::new(ImageData::new(100, false, 100, 40, Vec::new()));
        let draw = ImageDraw {
            image,
            placement: 1,
            grid: (10, 2),
            src: [0, 0, 100, 40],
            part: [0, 0, 10, 2],
            at: (-3, 5),
            z: 0,
            offset: (0, 0),
        };
        let clipped = draw.clip(5, 6).unwrap();
        assert_eq!(clipped.part, [3, 0, 5, 1]);
        assert_eq!(clipped.at, (0, 5));
        // 10x20 cells, the image fills 10x2 cells exactly (100x40 px).
        assert_eq!(clipped.part_source((10, 20)), Some([30, 0, 50, 20]));
        assert!(draw.clip(5, 5).is_none());
        assert!(draw.is_whole());
    }

    #[test]
    fn backend_detection() {
        let env = |pairs: &'static [(&'static str, &'static str)]| {
            move |k: &str| {
                pairs
                    .iter()
                    .find(|(n, _)| *n == k)
                    .map(|(_, v)| v.to_string())
            }
        };
        use GraphicsBackend::*;
        assert_eq!(
            GraphicsBackend::detect(env(&[("TERM", "xterm-kitty")])),
            Kitty
        );
        assert_eq!(
            GraphicsBackend::detect(env(&[("TERM_PROGRAM", "ghostty")])),
            Kitty
        );
        assert_eq!(
            GraphicsBackend::detect(env(&[("TERM_PROGRAM", "WezTerm")])),
            Kitty
        );
        assert_eq!(GraphicsBackend::detect(env(&[("TERM", "foot")])), Sixel);
        assert_eq!(GraphicsBackend::detect(env(&[("WT_SESSION", "x")])), Sixel);
        assert_eq!(
            GraphicsBackend::detect(env(&[("TERM", "xterm-256color")])),
            HalfBlocks
        );
        assert_eq!(
            GraphicsBackend::detect(env(&[("TERM", "xterm-kitty"), ("TMUX", "/tmp/t,1,0")])),
            HalfBlocks
        );
        assert_eq!(
            GraphicsBackend::detect(env(&[
                ("TERM", "xterm-kitty"),
                ("FRESH_TERMINAL_GRAPHICS", "off")
            ])),
            Off
        );
    }

    #[test]
    fn kitty_command_chunks_large_payloads() {
        let payload = vec![b'A'; 9000];
        let out = String::from_utf8(kitty_command("a=t,i=1", &payload)).unwrap();
        let chunks: Vec<&str> = out.split("\x1b\\").filter(|c| !c.is_empty()).collect();
        assert_eq!(chunks.len(), 3);
        assert!(chunks[0].starts_with("\x1b_Ga=t,i=1,m=1;"));
        assert!(chunks[1].starts_with("\x1b_Gm=1,q=2;"));
        assert!(chunks[2].starts_with("\x1b_Gm=0,q=2;"));
    }
}
