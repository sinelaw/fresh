//! The outer terminal: how pictures reach it ([`GraphicsBackend`]), chosen
//! from its environment and what it answers when asked ([`GraphicsProbe`]),
//! and what the embedded terminals share about it ([`GraphicsHost`]).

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
    /// Drawn by the window Fresh renders into (the GUI): the frame hands
    /// the visible pieces over as pixels and the frontend paints them over
    /// the cells (the GUI's `frame_images`).
    Frontend = 4,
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
            4 => Self::Frontend,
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
    /// misplace both kinds of image. [`GraphicsBackend::detect_probed`]
    /// also asks the terminal.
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

    /// [`GraphicsBackend::detect`], told what the terminal answered when it
    /// was asked ([`GraphicsProbe`]). The answer counts only where
    /// [`GraphicsBackend::worth_asking`]. So an xterm built with sixel, a
    /// terminal reached over ssh (its `TERM_PROGRAM` left behind) or one
    /// Fresh has no name for draws images too.
    pub fn detect_probed(
        get: impl Fn(&str) -> Option<String>,
        probed: Option<GraphicsBackend>,
    ) -> Self {
        match probed {
            Some(answer @ (Self::Kitty | Self::Sixel)) if Self::worth_asking(&get) => answer,
            _ => Self::detect(&get),
        }
    }

    /// Whether the terminal's answer to [`GRAPHICS_QUERY`] would decide
    /// anything: its environment names no terminal that draws images, nor a
    /// choice of its own (`FRESH_TERMINAL_GRAPHICS`), nor a multiplexer —
    /// which answers for itself rather than for the terminal that would
    /// draw, and is still in `TERM` where ssh left its other variables
    /// behind — and it isn't the Linux console, which draws none.
    pub fn worth_asking(get: impl Fn(&str) -> Option<String>) -> bool {
        let var = |name: &str| get(name).filter(|v| !v.is_empty());
        let term = var("TERM").unwrap_or_default();
        Self::detect(&get) == Self::HalfBlocks
            && var("FRESH_TERMINAL_GRAPHICS")
                .and_then(|v| Self::parse(&v))
                .is_none()
            && var("TMUX").is_none()
            && var("STY").is_none()
            && var("ZELLIJ").is_none()
            && term != "linux"
            && !term.starts_with("screen")
            && !term.starts_with("tmux")
    }
}

/// The question [`GraphicsProbe`] reads the answer to: a kitty graphics
/// query (a 1×1 image, `a=q`, so nothing is stored or shown) and then the
/// primary device attributes (`CSI c`), which every terminal answers. A
/// terminal with kitty graphics answers the query first; the attributes
/// list `4` where it draws sixel. A terminal that knows neither ignores the
/// query.
pub const GRAPHICS_QUERY: &[u8] = b"\x1b_Gi=7231,s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\\x1b[c";

/// The id [`GRAPHICS_QUERY`] asks with.
pub const GRAPHICS_QUERY_ID: u32 = 7231;

/// What the outer terminal answered to [`GRAPHICS_QUERY`]: kitty graphics
/// when it answered the query OK before its device attributes, sixel when
/// the attributes list it, half blocks otherwise.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct GraphicsProbe {
    /// The query was answered OK, and the attributes that end the answer
    /// have not come yet.
    kitty: bool,
    answer: Option<GraphicsBackend>,
}

impl GraphicsProbe {
    /// The answer, once the device attributes have come.
    pub fn answer(&self) -> Option<GraphicsBackend> {
        self.answer
    }

    /// A kitty graphics reply came (to this query, or to anything else).
    pub fn kitty_reply(&mut self, id: u32, ok: bool) {
        if id == GRAPHICS_QUERY_ID && ok {
            self.kitty = true;
        }
    }

    /// The device attributes came: the answer is complete. Returns whether
    /// it changed. A later question (another client's terminal, say) starts
    /// afresh.
    pub fn device_attributes(&mut self, attributes: &[u16]) -> bool {
        // The first number is the terminal's class; the features follow it.
        let sixel = attributes.iter().skip(1).any(|&a| a == 4);
        let answer = if self.kitty {
            GraphicsBackend::Kitty
        } else if sixel {
            GraphicsBackend::Sixel
        } else {
            GraphicsBackend::HalfBlocks
        };
        self.kitty = false;
        self.answer.replace(answer) != Some(answer)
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
    // Not graphics: the terminal's own bidi handling (`BidiTerminal`).
    "MLTERM",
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
    /// What the frame painted, in paint order, since the first of
    /// `painted` (see [`GraphicsHost::record_cover`]).
    covers: Mutex<Vec<ratatui::layout::Rect>>,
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
            covers: Mutex::new(Vec::new()),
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
    /// How many of the frame's covers ([`GraphicsHost::record_cover`]) were
    /// painted before it: the ones after are over it.
    pub covers_from: usize,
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
                    GraphicsBackend::Kitty | GraphicsBackend::Sixel | GraphicsBackend::Frontend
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
    pub fn record_painted(&self, mut painted: PaintedImage) {
        painted.covers_from = self.inner.covers.lock().map_or(0, |c| c.len());
        if let Ok(mut list) = self.inner.painted.lock() {
            list.push(painted);
        }
    }

    /// Note cells the frame painted over, outright, after whatever pane
    /// painted under them: a layer's box, its text, its border.
    ///
    /// The cells under an image can't always say they were painted over: a
    /// dialog's blank cell on the editor's own background is the very cell
    /// the pane left under its picture. So what is painted is said here as
    /// well, in paint order, and an image is cut by what came after it.
    /// Only while some image waits to be judged: nothing painted before the
    /// first one can be over it.
    pub fn record_cover(&self, area: ratatui::layout::Rect) {
        if area.is_empty() {
            return;
        }
        if self.inner.painted.lock().map_or(true, |p| p.is_empty()) {
            return;
        }
        if let Ok(mut covers) = self.inner.covers.lock() {
            covers.push(area);
        }
    }

    /// What the frame painted since the first image ([`Self::record_cover`]).
    pub fn take_covers(&self) -> Vec<ratatui::layout::Rect> {
        self.inner
            .covers
            .lock()
            .map(|mut list| std::mem::take(&mut *list))
            .unwrap_or_default()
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

    #[test]
    fn the_terminals_answer_decides_where_its_environment_does_not() {
        use GraphicsBackend::*;
        let env = |pairs: &'static [(&'static str, &'static str)]| {
            move |name: &str| {
                pairs
                    .iter()
                    .find(|(k, _)| *k == name)
                    .map(|(_, v)| v.to_string())
            }
        };
        let xterm = env(&[("TERM", "xterm-256color")]);
        assert_eq!(GraphicsBackend::detect_probed(xterm, Some(Sixel)), Sixel);
        assert_eq!(GraphicsBackend::detect_probed(xterm, Some(Kitty)), Kitty);
        assert_eq!(
            GraphicsBackend::detect_probed(xterm, Some(HalfBlocks)),
            HalfBlocks
        );
        assert_eq!(GraphicsBackend::detect_probed(xterm, None), HalfBlocks);
        // A terminal its environment names keeps what it is known for.
        let foot = env(&[("TERM", "foot")]);
        assert_eq!(GraphicsBackend::detect_probed(foot, Some(Kitty)), Sixel);
        let kitty = env(&[("TERM", "xterm-kitty")]);
        assert_eq!(
            GraphicsBackend::detect_probed(kitty, Some(HalfBlocks)),
            Kitty
        );
        // A multiplexer answers for itself, and a choice is a choice.
        let tmux = env(&[("TERM", "tmux-256color"), ("TMUX", "/tmp/t,1,0")]);
        assert_eq!(
            GraphicsBackend::detect_probed(tmux, Some(Sixel)),
            HalfBlocks
        );
        // Nor does a multiplexer ssh left in `TERM`, nor the Linux console.
        for pairs in [
            &[("TERM", "screen-256color")][..],
            &[("TERM", "tmux-256color")],
            &[("TERM", "linux")],
        ] {
            let e = env(pairs);
            assert!(!GraphicsBackend::worth_asking(e), "{pairs:?}");
            assert_eq!(GraphicsBackend::detect_probed(e, Some(Sixel)), HalfBlocks);
        }
        assert!(GraphicsBackend::worth_asking(xterm));
        assert!(!GraphicsBackend::worth_asking(kitty));
        let chosen = env(&[
            ("TERM", "xterm"),
            ("FRESH_TERMINAL_GRAPHICS", "half_blocks"),
        ]);
        assert_eq!(
            GraphicsBackend::detect_probed(chosen, Some(Sixel)),
            HalfBlocks
        );
    }

    #[test]
    fn a_probe_reads_kitty_then_sixel_then_nothing() {
        use GraphicsBackend::*;
        let mut probe = GraphicsProbe::default();
        assert_eq!(probe.answer(), None);
        // xterm with sixel: no kitty reply, `4` among the attributes.
        assert!(probe.device_attributes(&[63, 1, 2, 4, 6, 9, 15, 22]));
        assert_eq!(probe.answer(), Some(Sixel));
        // kitty: the query answered OK first.
        probe.kitty_reply(GRAPHICS_QUERY_ID, true);
        assert!(probe.device_attributes(&[62, 22]));
        assert_eq!(probe.answer(), Some(Kitty));
        // Another terminal answering afterwards starts afresh; a reply to
        // another id, or an error, is no kitty graphics.
        probe.kitty_reply(1, true);
        probe.kitty_reply(GRAPHICS_QUERY_ID, false);
        assert!(probe.device_attributes(&[62, 22]));
        assert_eq!(probe.answer(), Some(HalfBlocks));
        // The class is not a feature: a VT-class `4` is no sixel.
        assert!(!probe.device_attributes(&[4, 6]));
        assert_eq!(probe.answer(), Some(HalfBlocks));
    }
}
