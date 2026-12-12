//! The outer terminal: how pictures reach it ([`GraphicsBackend`]), chosen
//! from its environment, and what the embedded terminals share about it
//! ([`GraphicsHost`]).

use super::image::{ImageData, ImageDraw};
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU8, Ordering};
use std::sync::{Arc, Mutex};

/// Cell size assumed when the outer terminal did not report one.
pub const FALLBACK_CELL_PX: (u16, u16) = (10, 20);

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

/// Whether a program asking if the terminal can show images (a kitty
/// graphics query) is told it can.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum ImageAdvertising {
    /// When images are drawn as real images: kitty graphics or sixel, not
    /// half blocks, where a program's own text rendering does as well.
    Auto = 0,
    Always = 1,
    Never = 2,
}

impl ImageAdvertising {
    fn from_u8(v: u8) -> Self {
        match v {
            1 => Self::Always,
            2 => Self::Never,
            _ => Self::Auto,
        }
    }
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
    /// contour); half blocks otherwise — including inside tmux, screen or
    /// Zellij, which sit between Fresh and whatever would draw and would
    /// misplace both kinds of image.
    pub fn detect(get: impl Fn(&str) -> Option<String>) -> Self {
        let var = |name: &str| get(name).filter(|v| !v.is_empty());
        if let Some(choice) = var("FRESH_TERMINAL_GRAPHICS").and_then(|v| Self::parse(&v)) {
            return choice;
        }
        if var("TMUX").is_some() || var("STY").is_some() || var("ZELLIJ").is_some() {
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
    "ZELLIJ",
    "KITTY_WINDOW_ID",
    "WT_SESSION",
    "KONSOLE_VERSION",
];

/// A number that differs from one process to the next.
fn random_u32() -> u32 {
    use std::hash::{BuildHasher, Hasher};
    let mut hasher = std::collections::hash_map::RandomState::new().build_hasher();
    hasher.write_u32(std::process::id());
    hasher.finish() as u32
}

/// The outer terminal as the embedded terminals see it: how pictures reach
/// it and its cell size in pixels. One per editor, cloned (it is an `Arc`)
/// into every terminal; the PTY reader threads read it, the UI thread sets it.
#[derive(Clone, Default)]
pub struct GraphicsHost {
    inner: Arc<HostInner>,
}

struct HostInner {
    backend: AtomicU8,
    /// What the environment suggested, for when the user didn't choose.
    detected: AtomicU8,
    /// Whether programs may use the kitty graphics protocol at all.
    enabled: AtomicBool,
    /// An [`ImageAdvertising`].
    advertising: AtomicU8,
    /// Cell size in pixels, `width << 16 | height`; 0 when unknown.
    cell_px: AtomicU32,
    /// What the panes painted this frame for the outer terminal to draw.
    painted: Mutex<Vec<PaintedImage>>,
    /// The images the panes painted this frame hold, shown or not, for an
    /// outer kitty to be sent ahead of showing them.
    held: Mutex<Vec<Arc<ImageData>>>,
    /// The id each image (by its key) has on an outer kitty.
    /// Shared because a pane paints placeholder cells naming it before the
    /// frame sends the image.
    kitty_ids: Mutex<std::collections::HashMap<u64, u32>>,
    next_kitty_id: AtomicU32,
}

impl Default for HostInner {
    fn default() -> Self {
        Self {
            backend: AtomicU8::new(GraphicsBackend::HalfBlocks as u8),
            detected: AtomicU8::new(GraphicsBackend::HalfBlocks as u8),
            enabled: AtomicBool::new(true),
            // Until the editor applies `terminal.advertise_image_support`: a
            // host on its own answers what it is asked.
            advertising: AtomicU8::new(ImageAdvertising::Always as u8),
            cell_px: AtomicU32::new(0),
            painted: Mutex::new(Vec::new()),
            held: Mutex::new(Vec::new()),
            kitty_ids: Mutex::new(std::collections::HashMap::new()),
            // Ids start at a random point: the outer kitty's image ids are
            // shared with whatever else runs in it (a program that showed an
            // image before Fresh started), as its docs warn clients.
            next_kitty_id: AtomicU32::new(random_u32() % 0x00FF_FFFF),
        }
    }
}

/// A piece of an image a pane painted this frame, for the outer terminal to
/// draw over the frame's cells.
#[derive(Debug, Clone)]
pub struct PaintedImage {
    /// With `at` in frame cells, clipped to the pane.
    pub draw: ImageDraw,
    /// The cells it covers (row by row) as the pane left them, so the frame
    /// can tell which of them something later painted over.
    pub snapshot: Vec<ratatui::buffer::Cell>,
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

    /// Record what the outer terminal's environment suggests
    /// ([`GraphicsBackend::detect`]); returns whether it changed.
    pub fn set_detected_backend(&self, backend: GraphicsBackend) -> bool {
        self.inner.detected.swap(backend as u8, Ordering::Relaxed) != backend as u8
    }

    /// Use the user's choice, or what was detected when there is none.
    pub fn choose_backend(&self, choice: Option<GraphicsBackend>) {
        let detected = GraphicsBackend::from_u8(self.inner.detected.load(Ordering::Relaxed));
        self.set_backend(choice.unwrap_or(detected));
    }

    /// Let programs use the kitty graphics protocol, or not
    /// (`terminal.kitty_graphics`).
    pub fn set_enabled(&self, enabled: bool) {
        self.inner.enabled.store(enabled, Ordering::Relaxed);
    }

    /// When programs asking for image support are told the terminal has it
    /// (`terminal.advertise_image_support`).
    pub fn set_advertising(&self, advertising: ImageAdvertising) {
        self.inner
            .advertising
            .store(advertising as u8, Ordering::Relaxed);
    }

    /// Whether programs may show images at all. When they may not, their
    /// commands are ignored and unanswered, so they fall back to text.
    pub fn accepts_images(&self) -> bool {
        self.inner.enabled.load(Ordering::Relaxed) && self.backend() != GraphicsBackend::Off
    }

    /// Whether a program asking if images are supported is told they are.
    /// Unanswered, it uses its own text rendering; images it sends without
    /// asking are still shown.
    pub fn advertises_images(&self) -> bool {
        self.accepts_images()
            && match ImageAdvertising::from_u8(self.inner.advertising.load(Ordering::Relaxed)) {
                ImageAdvertising::Always => true,
                ImageAdvertising::Never => false,
                ImageAdvertising::Auto => matches!(
                    self.backend(),
                    GraphicsBackend::Kitty | GraphicsBackend::Sixel
                ),
            }
    }

    /// Whether pictures are drawn in pixels (kitty graphics, or sixel with
    /// the cell size known), rather than as colored half blocks, which give
    /// a cell two pixels: too few for text or fine lines in a picture.
    pub fn draws_pixels(&self) -> bool {
        self.accepts_images()
            && match self.backend() {
                GraphicsBackend::Kitty => true,
                GraphicsBackend::Sixel => self.cell_size().is_some(),
                _ => false,
            }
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

    /// The id image `key` has on an outer kitty, assigned on first use.
    /// Within 24 bits, so a placeholder cell's true-color foreground can
    /// carry it; never 0.
    pub fn kitty_image_id(&self, key: u64) -> u32 {
        let Ok(mut ids) = self.inner.kitty_ids.lock() else {
            return 1;
        };
        *ids.entry(key).or_insert_with(|| loop {
            let id = self.inner.next_kitty_id.fetch_add(1, Ordering::Relaxed) % 0x00FF_FFFF + 1;
            if id != 0 {
                break id;
            }
        })
    }

    /// Number the images on an outer kitty from `first` on, rather than from
    /// a random point: for output that is the same every run.
    pub fn number_kitty_images_from(&self, first: u32) {
        self.inner
            .next_kitty_id
            .store(first.saturating_sub(1), Ordering::Relaxed);
    }

    /// Forget image `key`'s kitty id (the image is gone).
    pub fn forget_kitty_image(&self, key: u64) {
        if let Ok(mut ids) = self.inner.kitty_ids.lock() {
            ids.remove(&key);
        }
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

    /// Note the images a pane painted this frame holds (see
    /// [`Self::take_held`]). Only an outer kitty is sent images ahead.
    pub fn record_held(&self, images: Vec<Arc<ImageData>>) {
        if images.is_empty() || !self.accepts_images() || self.backend() != GraphicsBackend::Kitty {
            return;
        }
        if let Ok(mut list) = self.inner.held.lock() {
            list.extend(images);
        }
    }

    /// The images the panes painted this frame hold, in the order each
    /// program sent them.
    pub fn take_held(&self) -> Vec<Arc<ImageData>> {
        self.inner
            .held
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

#[cfg(test)]
mod tests {
    use super::*;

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
}
